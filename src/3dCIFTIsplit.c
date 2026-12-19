/* CIFTI-2 dense, parcel and connectivity data. See the CIFTI-2 specification at
   https://www.nitrc.org/projects/cifti/ (MatrixIndicesMap and BrainModel).
   The first matrix dimension is NIfTI dim[5], not a spatial dimension. */
#include "3dCIFTIsplit.h"
#include <ctype.h>
#include <errno.h>
#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <expat.h>
#include <nifti2_io.h>

#ifdef CIFTI_READER_ONLY
/* The standalone reader needs neither AFNI headers nor a trace stack.
   Reader diagnostics use literal formats with their own trailing newline. */
# define ERROR_message(...)   fprintf(stderr, "** " __VA_ARGS__)
# define WARNING_message(...) fprintf(stderr, "++ WARNING: " __VA_ARGS__)
# define ENTRY(name)          ((void)0)
# define RETURN(value)        return (value)
#else
/* Bound user-supplied strings in diagnostics to fit AFNI's fixed
   message buffer. This has no effect on data, names or query output. */
# include "mrilib.h"
#endif

struct CiftiReader {
   CiftiInfo info;
   nifti_image *nim;
   znzFile fp;
};

const CiftiInfo *cifti_info(const CiftiReader *r)
{
   return &r->info;
}

/* Free one mapping, including partially parsed membership lists. */
static void free_axis(CiftiAxis *c)
{
   int i;
   if (!c) return;
   for (i = 0; i < c->nsurfaces; i++) free(c->surfaces[i].name);
   free(c->surfaces);
   for (i = 0; i < c->nmodels; i++) {
      free(c->models[i].structure);
      free(c->models[i].index);
   }
   for (i = 0; i < c->nparcels; i++) {
      CiftiParcel *parcel = c->parcels + i;
      int j;
      for (j = 0; j < parcel->nparts; j++) {
         free(parcel->parts[j].structure);
         free(parcel->parts[j].index);
      }
      free(parcel->parts);
      free(parcel->name);
   }
   free(c->parcels);
   if (c->names)
      for (i = 0; i < c->length; i++) free(c->names[i]);
   if (c->tables) {
      for (i = 0; i < c->length; i++) {
         CiftiLabelTable *table = c->tables + i;
         int j;
         for (j = 0; j < table->count; j++) free(table->entries[j].name);
         free(table->entries);
      }
      free(c->tables);
   }
   free(c->models);
   free(c->names);
   free(c->type);
   free(c->unit);
   free(c);
}

void cifti_close(CiftiReader *r)
{
   if (!r) return;
   if (r->info.mapping[1] != r->info.mapping[0]) free_axis(r->info.mapping[1]);
   free_axis(r->info.mapping[0]);
   if (r->fp) znzclose(r->fp);
   if (r->nim) nifti_image_free(r->nim);
   free(r);
}

/* Return an empty string for missing attributes, so required attributes
   fail the same type/range checks as empty values. */
static const char *attr(const char **attrs, const char *key)
{
   for (; *attrs; attrs += 2)
      if (!strcmp(*attrs, key)) return attrs[1];
   return "";
}

static const char *skip_space(const char *s)
{
   while (isspace((unsigned char)*s)) s++;
   return s;
}

/* Consume exactly one decimal integer. Do not accept truncated or
   overflowing counts as allocation sizes. */
static int parse_integer(const char **s, int *value)
{
   char *end;
   long n;
   errno = 0;
   n = strtol(*s, &end, 10);
   if (end == *s || errno || n < INT_MIN || n > INT_MAX) return 0;
   if (*end && *end != ',' && !isspace((unsigned char)*end)) return 0;
   *value = (int)n;
   *s = skip_space(end);
   return 1;
}

static int int_attr(const char **attrs, const char *key, int *value)
{
   const char *s = attr(attrs, key);
   return parse_integer(&s, value) && !*s;
}

static int real_value(const char **s, double *value)
{
   char *end;
   errno = 0;
   *value = strtod(*s, &end);
   if (end == *s || errno || !isfinite(*value) ||
       (*end && !isspace((unsigned char)*end))) return 0;
   *s = skip_space(end);
   return 1;
}

/* Expat may split a number or a map name between callbacks. Collect
   only the current leaf. Never allocate from an unchecked IndexCount. */
typedef enum {
   ROOT, MATRIX, AXIS, MODEL, VOLUME, NAMED, LABEL_TABLE, SURFACE, PARCEL,
   MAP_NAME, LABEL_ENTRY, INDICES, PARCEL_INDICES, TRANSFORM, IGNORE
} Element;

typedef struct {
   CiftiInfo *info;
   CiftiAxis *c;           /* current MatrixIndicesMap */
   XML_Parser parser;
   Element stack[6];       /* CIFTI / Matrix / axis / NamedMap / LabelTable / Label */
   int depth, skipped, matrix_seen, nmaps, has_transform, meter_exp;
   int xml_length, label_capacity;
   size_t used, capacity;
   char *text;
   const char *error;
} Parse;

static void parse_error(Parse *p, const char *message)
{
   p->error = message;
   XML_StopParser(p->parser, XML_FALSE);
}

/* An explicitly shared mapping is parsed and validated once. Distinct
   mappings can have different lengths, grids and membership lists. */
static int start_axis(Parse *p, const char **a)
{
   CiftiInfo *info = p->info;
   CiftiAxis *c;
   const char *dims = attr(a, "AppliesToMatrixDimension");
   const char *type = attr(a, "IndicesMapToDataType");
   const char prefix[] = "CIFTI_INDEX_TYPE_";
   int first, second, exponent, count;
   if (strncmp(type, prefix, strlen(prefix))) return 0;
   type += strlen(prefix);
   if (!*type || !parse_integer(&dims, &first) || first < 0 || first > 1) return 0;
   second = first;
   if (*dims && (*dims++ != ',' || !parse_integer(&dims, &second) || *dims ||
                 second != 1-first)) return 0;
   if (info->mapping[first] || info->mapping[second] ||
       info->size[first] != info->size[second]) return 0;
   p->c = c = calloc(1, sizeof(*c));
   if (!c) return 0;
   info->mapping[first] = c;
   info->mapping[second] = c;
   c->length = info->size[first];
   c->type = strdup(type);
   if (!c->type) return 0;
   p->nmaps = p->has_transform = 0;
   if (!strcmp(type, "PARCELS")) {
      if (c->length > p->xml_length / 8) return 0; /* at least <Parcel> */
      c->parcels = calloc(c->length, sizeof(*c->parcels));
      return c->parcels != NULL;
   }
   if (!strcmp(type, "SCALARS") || !strcmp(type, "LABELS")) {
      if (c->length > p->xml_length / 10) return 0; /* at least <NamedMap> */
      c->names = calloc(c->length, sizeof(char *));
      if (!strcmp(type, "LABELS")) {
         c->tables = calloc(c->length, sizeof(*c->tables));
         if (!c->tables) return 0;
      }
      return c->names != NULL;
   }
   if (!strcmp(type, "SERIES")) {
      const char *start = attr(a, "SeriesStart"), *step = attr(a, "SeriesStep");
      double scale;
      if (!int_attr(a, "NumberOfSeriesPoints", &count) || count != c->length ||
          !int_attr(a, "SeriesExponent", &exponent) ||
          !real_value(&start, &c->start) || *start ||
          !real_value(&step, &c->step) || *step) return 0;
      scale = pow(10.0, exponent);
      c->start *= scale;
      c->step *= scale;
      c->unit = strdup(attr(a, "SeriesUnit"));
      return c->unit && *c->unit && isfinite(c->start) && isfinite(c->step)
             && c->step != 0;
   }
   return 1;
}

/* Each NamedMap has its own key space. Retain the full table even
   when some of its entries occur only in a different structure. */
static int start_label(Parse *p, const char **a)
{
   const char *channel[] = {"Red", "Green", "Blue", "Alpha"};
   CiftiLabelTable *table = p->c->tables + p->nmaps;
   CiftiLabel label = {0};
   int i, key;
   if (!int_attr(a, "Key", &key)) return 0;
   label.key = key;
   for (i = 0; i < 4; i++) {
      const char *s = attr(a, channel[i]);
      if (!real_value(&s, &label.rgba[i]) || *s ||
          label.rgba[i] < 0 || label.rgba[i] > 1) return 0;
   }
   if (table->count == p->label_capacity) {
      CiftiLabel *entries;
      size_t n = table->count ? 2u * table->count : 16;
      if (n > INT_MAX || n > SIZE_MAX / sizeof(*entries)) return 0;
      entries = realloc(table->entries, n * sizeof(*entries));
      if (!entries) return 0;
      table->entries = entries;
      p->label_capacity = (int)n;
   }
   table->entries[table->count++] = label;
   return 1;
}

static int by_key(const void *a, const void *b)
{
   int32_t x = ((const CiftiLabel *)a)->key, y = ((const CiftiLabel *)b)->key;
   return (x > y) - (x < y);
}

/* A duplicate key would silently change the meaning of every sample
   assigned to it. Sort once for binary search during payload reads. */
static int finish_table(CiftiLabelTable *table)
{
   int i;
   if (!table->count) return 0;
   qsort(table->entries, table->count, sizeof(CiftiLabel), by_key);
   for (i = 1; i < table->count; i++)
      if (table->entries[i].key == table->entries[i-1].key) return 0;
   return 1;
}

/* Return the borrowed structure suffix. Dense structure names also
   serve as file components, so permit only CIFTI tokens. */
static const char *structure_name(const char **a)
{
   const char *s = attr(a, "BrainStructure");
   const char prefix[] = "CIFTI_STRUCTURE_";
   if (strncmp(s, prefix, strlen(prefix))) return NULL;
   s += strlen(prefix);
   return *s && strspn(s, "ABCDEFGHIJKLMNOPQRSTUVWXYZ_0123456789") == strlen(s) ? s : NULL;
}

/* Check the interval against the matrix before accepting a model. */
static int start_model(CiftiAxis *c, const char **a)
{
   const char *name = structure_name(a), *type = attr(a, "ModelType");
   CiftiModel *m;
   int i, surface = !strcmp(type, "CIFTI_MODEL_TYPE_SURFACE");
   if (!name) return 0;
   for (i = 0; i < c->nmodels; i++)
      if (surface == (c->models[i].vertices > 0) &&
          !strcmp(name, c->models[i].structure)) return 0;
   if (c->nmodels >= c->length ||
       (size_t)c->nmodels >= SIZE_MAX / sizeof(*m)) return 0;
   m = realloc(c->models, (c->nmodels + 1u) * sizeof(*m));
   if (!m) return 0;
   c->models = m;
   m += c->nmodels++;
   memset(m, 0, sizeof(*m));
   m->structure = strdup(name);
   if (!m->structure || !int_attr(a, "IndexOffset", &m->offset) ||
       !int_attr(a, "IndexCount", &m->count) || m->count < 1 ||
       m->offset < 0 || m->offset > c->length - m->count) return 0;
   if (surface)
      return int_attr(a, "SurfaceNumberOfVertices", &m->vertices)
             && m->vertices >= m->count;
   if (strcmp(type, "CIFTI_MODEL_TYPE_VOXELS") ||
       m->count > c->length - c->nvoxels) return 0;
   c->nvoxels += m->count;
   return 1;
}

static int volume_dimensions(CiftiAxis *c, const char *s)
{
   int i, n = 1;
   if (c->dims[0]) return 0;
   for (i = 0; i < 3; i++) {
      if (i && *s++ != ',') return 0;
      if (!parse_integer(&s, &c->dims[i]) || c->dims[i] <= 0 ||
          c->dims[i] > INT_MAX / n) return 0;
      n *= c->dims[i];
   }
   return !*s;
}

/* Surface declarations and parcel vertex lists may arrive in either order.
   Resolve them by structure once the entire mapping has been read. */
static int start_surface(Parse *p, const char **a)
{
   const char *name = structure_name(a);
   CiftiParcelSurface *surfaces;
   int i, vertices;
   if (!name || !int_attr(a, "SurfaceNumberOfVertices", &vertices) || vertices < 1)
      return 0;
   for (i = 0; i < p->c->nsurfaces; i++)
      if (!strcmp(p->c->surfaces[i].name, name)) return 0;
   if ((size_t)p->c->nsurfaces >= SIZE_MAX / sizeof(*surfaces)) return 0;
   surfaces = realloc(p->c->surfaces, (p->c->nsurfaces+1u)*sizeof(*surfaces));
   if (!surfaces) return 0;
   p->c->surfaces = surfaces;
   surfaces[p->c->nsurfaces].vertices = vertices;
   surfaces[p->c->nsurfaces].name = strdup(name);
   if (!surfaces[p->c->nsurfaces].name) return 0;
   p->c->nsurfaces++;
   return 1;
}

/* A parcel may have one voxel list and one vertex list per structure.
   Empty parcels still represent columns and must retain their positions. */
static int start_part(CiftiParcel *parcel, const char *structure)
{
   int i;
   CiftiParcelPart *parts;
   for (i = 0; i < parcel->nparts; i++) {
      const char *other = parcel->parts[i].structure;
      if (structure ? other && !strcmp(other, structure) : !other) return 0;
   }
   if ((size_t)parcel->nparts >= SIZE_MAX / sizeof(*parts)) return 0;
   parts = realloc(parcel->parts, (parcel->nparts+1u)*sizeof(*parts));
   if (!parts) return 0;
   parcel->parts = parts;
   parts += parcel->nparts++;
   memset(parts, 0, sizeof(*parts));
   if (structure) parts->structure = strdup(structure);
   return !structure || parts->structure != NULL;
}

/* Match elements by parent as well as tag. Metadata contents may
   contain unrelated names and voxel lists. */
static Element begin_element(Parse *p, const char *name, const char **a)
{
   CiftiAxis *c = p->c;
   if (!p->depth) {
      const char *version = attr(a, "Version");
      if (!strcmp(name, "CIFTI") && (!strcmp(version, "2") || !strcmp(version, "2.0")))
         return ROOT;
      parse_error(p, "expected CIFTI version 2");
      return IGNORE;
   }
   switch (p->stack[p->depth-1]) {
      case ROOT:
         if (!strcmp(name, "Matrix") && !p->matrix_seen) {
            p->matrix_seen = 1;
            return MATRIX;
         }
         break;
      case MATRIX:
         if (!strcmp(name, "MatrixIndicesMap") && start_axis(p, a)) return AXIS;
         break;
      case AXIS:
         if (c->names) {
            if (!strcmp(name, "NamedMap") && p->nmaps < c->length) return NAMED;
            break;
         }
         if (c->parcels || !strcmp(c->type, "BRAIN_MODELS")) {
            if (!strcmp(name, "Volume") &&
                volume_dimensions(c, attr(a, "VolumeDimensions"))) return VOLUME;
            if (!c->parcels) {
               if (!strcmp(name, "BrainModel") && start_model(c, a)) return MODEL;
            } else {
               if (!strcmp(name, "Surface") && start_surface(p, a)) return SURFACE;
               if (!strcmp(name, "Parcel") && c->nparcels < c->length) {
                  const char *title = attr(a, "Name");
                  if (*title) {
                     CiftiParcel *parcel = c->parcels + c->nparcels++;
                     parcel->name = strdup(title);
                     if (parcel->name) return PARCEL;
                  }
               }
            }
         } else return IGNORE;
         break;
      case PARCEL: {
         CiftiParcel *parcel = c->parcels + c->nparcels-1;
         if (!strcmp(name, "VoxelIndicesIJK") && start_part(parcel, NULL))
            return PARCEL_INDICES;
         if (!strcmp(name, "Vertices")) {
            const char *structure = structure_name(a);
            if (structure && start_part(parcel, structure)) return PARCEL_INDICES;
         }
         break;
      }
      case NAMED:
         if (!strcmp(name, "MapName") && !c->names[p->nmaps]) return MAP_NAME;
         if (!strcmp(name, "LabelTable") && c->tables && !c->tables[p->nmaps].count) {
            p->label_capacity = 0;
            return LABEL_TABLE;
         }
         break;
      case LABEL_TABLE:
         if (!strcmp(name, "Label") && start_label(p, a)) return LABEL_ENTRY;
         break;
      case MODEL: {
         CiftiModel *m = &c->models[c->nmodels-1];
         if (!m->index && !strcmp(name, m->vertices ? "VertexIndices" :
                                                      "VoxelIndicesIJK"))
            return INDICES;
         break;
      }
      case VOLUME:
         if (!strcmp(name, "TransformationMatrixVoxelIndicesIJKtoXYZ") &&
             !p->has_transform && int_attr(a, "MeterExponent", &p->meter_exp))
            return TRANSFORM;
         break;
      default: break;
   }
   if (strcmp(name, "MetaData") || p->stack[p->depth-1] >= MAP_NAME) {
      ERROR_message("Invalid CIFTI element <%.4096s>\n", name);
      parse_error(p, "unexpected element or invalid attributes");
   }
   return IGNORE;
}

static void XMLCALL xml_start(void *user, const char *name, const char **a)
{
   Parse *p = user;
   Element kind;
   if (p->skipped) { p->skipped++; return; }
   if (p->depth >= (int)(sizeof(p->stack)/sizeof(*p->stack))) {
      parse_error(p, "excessive XML nesting");
      return;
   }
   kind = begin_element(p, name, a);
   if (kind == IGNORE) p->skipped = 1;
   else p->stack[p->depth++] = kind;
   p->used = 0;
}

static void XMLCALL xml_text(void *user, const char *text, int length)
{
   Parse *p = user;
   char *buf;
   if (p->skipped || !p->depth || p->stack[p->depth-1] < MAP_NAME) return;
   if (p->used + length + 1 > p->capacity) {
      p->capacity = (p->used + length + 1) * 2;
      buf = realloc(p->text, p->capacity);
      if (!buf) { parse_error(p, "out of memory"); return; }
      p->text = buf;
   }
   memcpy(p->text + p->used, text, length);
   p->used += length;
   p->text[p->used] = '\0';
}

/* Retain voxel triples until the whole mapping is available, since
   Volume may follow the BrainModel elements. */
static int parse_indices(CiftiModel *m, const char *s, size_t length)
{
   size_t i, width = m->vertices ? 1 : 3, n;
   if ((size_t)m->count > length / width) return 0;
   n = width * m->count;
   m->index = calloc(n, sizeof(int));
   if (!m->index) return 0;
   for (i = 0; i < n; i++)
      if (!parse_integer(&s, m->index + i) || m->index[i] < 0 ||
          (m->vertices && m->index[i] >= m->vertices)) return 0;
   return !*s;
}

/* Parcel lists have no IndexCount attribute. Count tokens first and
   keep complete voxel triples until the volume dimensions are known. */
static int parcel_indices(CiftiParcel *parcel, const char *s)
{
   CiftiParcelPart *part = parcel->parts + parcel->nparts-1;
   int width = part->structure ? 1 : 3, i, n = 0;
   const char *token = skip_space(s);
   while (*token) {
      n++;
      while (*token && !isspace((unsigned char)*token)) token++;
      token = skip_space(token);
   }
   if (!n) return 1;
   if (n % width) return 0;
   part->index = calloc(n, sizeof(int));
   if (!part->index) return 0;
   for (i = 0; i < n; i++)
      if (!parse_integer(&s, &part->index[i]) || part->index[i] < 0) return 0;
   part->count = n / width;
   if (part->structure) parcel->nvertices += part->count;
   else parcel->nvoxels = part->count;
   return !*s;
}

/* Convert the first three rows from 10^MeterExponent meters to mm.
   The homogeneous row is dimensionless. */
static int parse_transform(Parse *p, const char *s)
{
   int i, j;
   double (*a)[4] = p->c->affine, scale = pow(10.0, p->meter_exp + 3.0);
   nifti_dmat44 mat;
   for (i = 0; i < 4; i++)
      for (j = 0; j < 4; j++) {
         if (!real_value(&s, &a[i][j])) return 0;
         if (i < 3) a[i][j] *= scale;
         if (!isfinite(a[i][j]) || fabs(a[i][j]) > FLT_MAX) return 0;
         mat.m[i][j] = a[i][j];
      }
   return !*s && !a[3][0] && !a[3][1] && !a[3][2] && a[3][3] == 1 &&
          nifti_dmat44_inverse(mat).m[3][3] != 0;
}

static int check_parcels(CiftiAxis *c);
static int check_models(CiftiAxis *c);

static void XMLCALL xml_end(void *user, const char *name)
{
   Parse *p = user;
   CiftiAxis *c = p->c;
   const char *s = p->used ? p->text : "";
   (void)name;
   if (p->skipped) { p->skipped--; return; }
   switch (p->stack[--p->depth]) {
      case AXIS:
         if ((c->names && p->nmaps != c->length) || (c->dims[0] && !p->has_transform))
            parse_error(p, "incomplete axis mapping");
         else if (c->parcels && !check_parcels(c))
            parse_error(p, "invalid parcel count, surface or membership");
         else if (!strcmp(c->type, "BRAIN_MODELS") && !check_models(c))
            parse_error(p, "invalid brain model mapping");
         p->c = NULL;
         break;
      case TRANSFORM:
         p->has_transform = parse_transform(p, s);
         if (!p->has_transform) parse_error(p, "invalid volume affine");
         break;
      case MAP_NAME:
         c->names[p->nmaps] = strdup(s);
         if (!c->names[p->nmaps]) parse_error(p, "out of memory");
         break;
      case LABEL_ENTRY: {
         CiftiLabelTable *table = c->tables + p->nmaps;
         table->entries[table->count-1].name = strdup(s);
         if (!table->entries[table->count-1].name) parse_error(p, "out of memory");
         break;
      }
      case LABEL_TABLE:
         if (!finish_table(c->tables + p->nmaps))
            parse_error(p, "empty label table or duplicate key");
         break;
      case NAMED:
         if (!c->names[p->nmaps]) parse_error(p, "missing MapName");
         else if (c->tables && !c->tables[p->nmaps].count)
            parse_error(p, "missing LabelTable");
         p->nmaps++;
         break;
      case INDICES:
         if (!parse_indices(&c->models[c->nmodels-1], s, p->used))
            parse_error(p, "invalid index list or IndexCount");
         break;
      case PARCEL_INDICES:
         if (!parcel_indices(c->parcels + c->nparcels-1, s))
            parse_error(p, "invalid parcel index list");
         break;
      case MODEL:
         if (!c->models[c->nmodels-1].index) parse_error(p, "missing index list");
         break;
      default: break;
   }
}

static int by_offset(const void *a, const void *b)
{
   return ((const CiftiModel *)a)->offset - ((const CiftiModel *)b)->offset;
}

static int by_index(const void *a, const void *b)
{
   return *(const int *)a - *(const int *)b;
}

/* Sort a scratch copy, leaving the dense-to-output order intact. */
static int unique_indices(int *indices, int n)
{
   int i;
   qsort(indices, n, sizeof(int), by_index);
   for (i = 1; i < n; i++)
      if (indices[i] == indices[i-1]) return 0;
   return 1;
}

/* Convert validated nonnegative IJK triples to flat offsets in place.
   volume_dimensions has already checked that nx*ny*nz fits in int. */
static int flatten_voxels(const int *dims, int *index, int count)
{
   int j;
   for (j = 0; j < count; j++) {
      const int *ijk = index + 3*(size_t)j;
      if (ijk[0] >= dims[0] || ijk[1] >= dims[1] || ijk[2] >= dims[2]) return 0;
      index[j] = ijk[0] + dims[0]*(ijk[1] + dims[1]*ijk[2]);
   }
   return 1;
}

/* Gather a single surface's vertex indices, or all voxel indices for
   a NULL surface. Parcel membership must be disjoint within that domain. */
static int check_members(CiftiAxis *c, const CiftiParcelSurface *surface, int *scratch)
{
   int i, j, n = 0;
   for (i = 0; i < c->nparcels; i++) {
      CiftiParcel *parcel = c->parcels + i;
      for (j = 0; j < parcel->nparts; j++) {
         CiftiParcelPart *part = parcel->parts + j;
         if (surface) {
            if (!part->structure || strcmp(surface->name, part->structure)) continue;
            part->vertices = surface->vertices;
         } else {
            if (part->structure) continue;
            if (!flatten_voxels(c->dims, part->index, part->count)) return 0;
         }
         if (part->count) memcpy(scratch+n, part->index, part->count*sizeof(int));
         n += part->count;
      }
   }
   return unique_indices(scratch, n) && (!surface || !n || scratch[n-1] < surface->vertices);
}

/* Only actual members need scratch space, even on a sparse large grid.
   The number of indices is bounded by the byte length of the XML. */
static int check_parcels(CiftiAxis *c)
{
   int i, j, ok, *scratch;
   size_t total = 0;
   if (c->nparcels != c->length) return 0;
   for (i = 0; i < c->nparcels; i++)
      total += c->parcels[i].nvertices + c->parcels[i].nvoxels;
   scratch = calloc(total ? total : 1, sizeof(int));
   if (!scratch) return 0;
   ok = check_members(c, NULL, scratch);
   for (i = 0; ok && i < c->nsurfaces; i++)
      ok = check_members(c, c->surfaces + i, scratch);
   free(scratch);
   /* A vertex list with no matching Surface still has zero mesh size. */
   for (i = 0; ok && i < c->nparcels; i++) {
      const CiftiParcel *parcel = c->parcels + i;
      for (j = 0; j < parcel->nparts; j++)
         if (parcel->parts[j].structure && !parcel->parts[j].vertices) return 0;
   }
   return ok;
}

/* Ascending offsets must tile the entire dense axis. Check vertex IDs
   within each surface and voxel IDs across all volume structures. */
static int check_models(CiftiAxis *c)
{
   int i, offset = 0, n = 0, *scratch;
   if (!c->nmodels || (c->nvoxels && !c->dims[0])) return 0;
   qsort(c->models, c->nmodels, sizeof(CiftiModel), by_offset);
   for (i = 0; i < c->nmodels; i++) {
      CiftiModel *m = c->models + i;
      if (m->offset != offset) return 0;
      offset += m->count;
      if (!m->vertices && !flatten_voxels(c->dims, m->index, m->count)) return 0;
   }
   if (offset != c->length) return 0;
   scratch = calloc(offset, sizeof(int));
   if (!scratch) return 0;
   for (i = 0; i < c->nmodels; i++) {
      CiftiModel *m = c->models + i;
      memcpy(scratch+n, m->index, m->count*sizeof(int));
      if (!m->vertices) n += m->count;
      else if (!unique_indices(scratch+n, m->count)) {
         free(scratch);
         return 0;
      }
   }
   i = unique_indices(scratch, n);
   free(scratch);
   return i;
}

/* Bind the conventional map and location views without copying indices.
   A seed export uses a scalar map axis and the selected target axis. */
static void set_mappings(CiftiInfo *c, CiftiAxis *rows, CiftiAxis *cols)
{
   c->mapping[0] = rows;
   c->mapping[1] = cols;
   c->axis[0] = rows->type;
   c->axis[1] = cols->type;
   c->size[0] = rows->length;
   c->size[1] = cols->length;
   c->names = rows->names;
   c->tables = rows->tables;
   c->start = rows->start;
   c->step = rows->step;
   c->unit = rows->unit;
   c->nmodels = cols->nmodels;
   c->models = cols->models;
   c->nvoxels = cols->nvoxels;
   c->nparcels = cols->nparcels;
   c->parcels = cols->parcels;
   memcpy(c->dims, cols->dims, sizeof(c->dims));
   memcpy(c->affine, cols->affine, sizeof(c->affine));
}

/* Parcel order matters, but the order of members within a parcel does
   not. Preserve the reader's XML order. Return -1 on allocation error. */
static int same_parcel(const CiftiParcel *a, const CiftiParcel *b)
{
   int i, j;
   if (strcmp(a->name, b->name) || a->nparts != b->nparts) return 0;
   for (i = 0; i < a->nparts; i++) {
      const CiftiParcelPart *x = a->parts+i, *y = NULL;
      for (j = 0; j < b->nparts; j++) {
         const char *s = b->parts[j].structure;
         if (x->structure ? s && !strcmp(s, x->structure) : !s) {
            y = b->parts+j;
            break;
         }
      }
      if (!y || x->count != y->count || x->vertices != y->vertices) return 0;
      if (x->count && memcmp(x->index, y->index, x->count*sizeof(int))) {
         int equal, *copy = calloc(x->count, 2*sizeof(int));
         if (!copy) return -1;
         memcpy(copy, x->index, x->count*sizeof(int));
         memcpy(copy+x->count, y->index, x->count*sizeof(int));
         qsort(copy, x->count, sizeof(int), by_index);
         qsort(copy+x->count, x->count, sizeof(int), by_index);
         equal = !memcmp(copy, copy+x->count, x->count*sizeof(int));
         free(copy);
         if (!equal) return 0;
      }
   }
   return 1;
}

/* Compare index meanings only. Matching axes imply nothing about the
   symmetry of the data. Shared MatrixIndicesMap elements need no scan. */
static int same_mapping(const CiftiAxis *a, const CiftiAxis *b)
{
   int i, j;
   if (a == b) return 1;
   if (a->length != b->length || strcmp(a->type, b->type)) return 0;
   if (a->unit) return !strcmp(a->unit, b->unit) && a->start == b->start && a->step == b->step;
   if (a->names) {
      for (i = 0; i < a->length; i++) {
         if (strcmp(a->names[i], b->names[i])) return 0;
         if (!a->tables) continue;
         if (a->tables[i].count != b->tables[i].count) return 0;
         for (j = 0; j < a->tables[i].count; j++) {
            const CiftiLabel *x = a->tables[i].entries+j, *y = b->tables[i].entries+j;
            if (x->key != y->key || strcmp(x->name, y->name) ||
                memcmp(x->rgba, y->rgba, sizeof(x->rgba))) return 0;
         }
      }
      return 1;
   }
   if (!a->models && !a->parcels) return -1;
   if (memcmp(a->dims, b->dims, sizeof(a->dims)) || a->nmodels != b->nmodels ||
       a->nsurfaces != b->nsurfaces) return 0;
   for (i = 0; i < 4; i++)
      for (j = 0; j < 4; j++)
         if (a->affine[i][j] != b->affine[i][j]) return 0;
   for (i = 0; i < a->nmodels; i++) {
      const CiftiModel *x = a->models+i, *y = b->models+i;
      if (strcmp(x->structure, y->structure) || x->vertices != y->vertices ||
          x->count != y->count || memcmp(x->index, y->index, x->count*sizeof(int))) return 0;
   }
   for (i = 0; i < a->nsurfaces; i++) {
      for (j = 0; j < b->nsurfaces; j++)
         if (!strcmp(a->surfaces[i].name, b->surfaces[j].name)) break;
      if (j == b->nsurfaces || a->surfaces[i].vertices != b->surfaces[j].vertices) return 0;
   }
   for (i = 0; i < a->nparcels; i++) {
      int match = same_parcel(a->parcels+i, b->parcels+i);
      if (match != 1) return match;
   }
   return 1;
}

static const char *matrix_type(const CiftiInfo *c)
{
   const char *a = c->axis[0], *b = c->axis[1];
   if (!strcmp(b, "BRAIN_MODELS")) {
      if (!strcmp(a, "SCALARS")) return "dscalar";
      if (!strcmp(a, "SERIES")) return "dtseries";
      if (!strcmp(a, "LABELS")) return "dlabel";
      if (!strcmp(a, "BRAIN_MODELS")) return "dconn";
      if (!strcmp(a, "PARCELS")) return "dpconn";
   } else if (!strcmp(b, "PARCELS")) {
      if (!strcmp(a, "SCALARS")) return "pscalar";
      if (!strcmp(a, "LABELS")) return "plabel";
      if (!strcmp(a, "SERIES")) return "ptseries";
      if (!strcmp(a, "BRAIN_MODELS")) return "pdconn";
      if (!strcmp(a, "PARCELS")) return "pconn";
   } else if (!strcmp(b, "SCALARS") && !strcmp(a, "SERIES")) return "sdseries";
   return "other";
}

/* CIFTI-2 Appendix A assigns intents to specific axis combinations.
   Trust the validated XML for all reads. An unspecified intent or a
   code we do not recognize makes no checkable claim about the axes. */
static void warn_intent(const char *path, int code, const CiftiInfo *c)
{
   const char *declared;
   switch (code) {
      case 3001: declared = "dconn";       break;
      case 3002: declared = "dtseries";    break;
      case 3003: declared = "pconn";       break;
      case 3004: declared = "ptseries";    break;
      case 3005: declared = "dtraj";       break;
      case 3006: declared = "dscalar";     break;
      case 3007: declared = "dlabel";      break;
      case 3008: declared = "pscalar";     break;
      case 3009: declared = "pdconn";      break;
      case 3010: declared = "dpconn";      break;
      case 3011: declared = "pconnseries"; break;
      case 3012: declared = "pconnscalar"; break;
      default: return;  /* includes 3000 (ConnUnknown) */
   }
   if (strcmp(declared, c->type))
      WARNING_message("%.4096s: NIfTI intent %d (%s) conflicts with "
                      "CIFTI XML. Using XML mappings %.128s x %.128s (%s).\n",
                      path, code, declared, c->axis[0], c->axis[1], c->type);
}

/* XML axis holding the parcel maps, or -1 for other matrix types. */
static int mixed_parcel_axis(const CiftiInfo *c)
{
   if (!strcmp(c->type, "dpconn")) return 0;
   if (!strcmp(c->type, "pdconn")) return 1;
   return -1;
}

/* Coordinate labels for non-temporal CIFTI-2 series. Unknown units are
   inspectable, but never imply seconds or an unlabeled scalar export. */
static const char *series_suffix(const CiftiInfo *c)
{
   if (!c->unit) return NULL;
   if (!strcmp(c->unit, "HERTZ"))  return "Hz";
   if (!strcmp(c->unit, "RADIAN")) return "rad";
   if (!strcmp(c->unit, "METER"))  return "m";
   return NULL;
}

static int time_series(const CiftiInfo *c)
{
   return c->unit && !strcmp(c->unit, "SECOND");
}

/* The XML exponent has already been applied to start and step. */
static double series_coordinate(const CiftiInfo *c, int index)
{
   return fma(index, c->step, c->start);
}

/* CIFTI needs no document type or entity declarations. */
static void XMLCALL reject_doctype(void *user, const char *name, const char *sys,
                                   const char *pub, int subset)
{
   (void)name; (void)sys; (void)pub; (void)subset;
   parse_error(user, "unexpected DOCTYPE");
}

static int read_mapping(CiftiInfo *c, const nifti1_extension *ext)
{
   ENTRY("read_mapping");
   Parse p = {0};
   int len = ext->esize - 8, ok;
   if (len < 1 || !ext->edata) RETURN(0);
   while (len && !ext->edata[len-1]) len--; /* NIfTI extension padding */
   p.info = c;
   p.xml_length = len;
   p.parser = XML_ParserCreate(NULL);
   if (!p.parser) RETURN(0);
   XML_SetUserData(p.parser, &p);
   XML_SetElementHandler(p.parser, xml_start, xml_end);
   XML_SetCharacterDataHandler(p.parser, xml_text);
   XML_SetStartDoctypeDeclHandler(p.parser, reject_doctype);
   ok = XML_Parse(p.parser, ext->edata, len, XML_TRUE) == XML_STATUS_OK;
   if (!ok)
      ERROR_message("CIFTI XML line %lu: %s\n",
                    (unsigned long)XML_GetCurrentLineNumber(p.parser),
                    p.error ? p.error : XML_ErrorString(XML_GetErrorCode(p.parser)));
   XML_ParserFree(p.parser);
   free(p.text);
   if (!ok || !c->mapping[0] || !c->mapping[1]) RETURN(0);
   set_mappings(c, c->mapping[0], c->mapping[1]);
   c->same_mapping = same_mapping(c->mapping[0], c->mapping[1]);
   c->type = matrix_type(c);
   c->can_split = mixed_parcel_axis(c) >= 0 ||
                  !strcmp(c->type, "dscalar") || !strcmp(c->type, "dlabel") ||
                  !strcmp(c->type, "pscalar") || !strcmp(c->type, "pconn") ||
                  !strcmp(c->type, "plabel") ||
                  ((!strcmp(c->type, "dtseries") || !strcmp(c->type, "ptseries") ||
                    !strcmp(c->type, "sdseries")) &&
                   ((time_series(c) && c->step > 0) ||
                    (series_suffix(c) && isfinite(series_coordinate(c, c->size[0]-1)))));
   /* Numeric access does not depend on the availability of an exporter
      or supported series units. Label maps require the typed key reader. */
   switch (c->datatype) {
      case DT_FLOAT32: case DT_FLOAT64: case DT_INT32: case DT_UINT32:
      case DT_INT16: case DT_UINT16: case DT_INT8: case DT_UINT8:
         c->can_read = !c->mapping[1]->tables;
         break;
      default: c->can_read = 0;
   }
   c->can_split = c->can_read && c->can_split;
   RETURN(1);
}

/* Keep NIfTI dimensions 5 and 6 intact even if an earlier THD read
   enabled shifting. Restore the caller's setting on every path. */
CiftiReader *cifti_open(const char *path)
{
   ENTRY("cifti_open");
   CiftiReader *r = calloc(1, sizeof(*r));
   nifti_image *nim;
   nifti1_extension *ext = NULL;
   int i, shift = nifti_get_alter_cifti();
   if (!r || !path) {
      ERROR_message("Cannot initialize CIFTI reader\n");
      free(r);
      RETURN(NULL);
   }
   nifti_set_alter_cifti(0);
   r->fp = nifti_image_open(path, "rb", &r->nim);
   nifti_set_alter_cifti(shift);
   nim = r->nim;
   if (!r->fp || !nim || nim->nifti_type != NIFTI_FTYPE_NIFTI2_1 ||
       nim->ndim != 6 || nim->nx != 1 || nim->ny != 1 || nim->nz != 1 ||
       nim->nt != 1 || nim->nu < 1 || nim->nu > INT_MAX || nim->nv < 1 ||
       nim->nv > INT_MAX || nim->nu*nim->nv != nim->nvox ||
       nim->iname_offset < 544 || nim->nbyper <= 0 ||
       nim->nvox > (INT64_MAX - nim->iname_offset) / nim->nbyper) {
      ERROR_message("Expected a two-axis CIFTI-2 file: %.4096s\n", path);
      cifti_close(r);
      RETURN(NULL);
   }
   r->info.datatype = nim->datatype;
   r->info.data_bytes = nim->nvox * nim->nbyper;
   r->info.size[0] = (int)nim->nu;
   r->info.size[1] = (int)nim->nv;
   for (i = 0; i < nim->num_ext; i++) {
      if (nim->ext_list[i].ecode != NIFTI_ECODE_CIFTI) continue;
      if (ext) { ext = NULL; break; }
      ext = nim->ext_list + i;
   }
   if (!ext || !read_mapping(&r->info, ext)) {
      ERROR_message("Missing or inconsistent CIFTI-2 mapping in %.4096s\n", path);
      cifti_close(r);
      RETURN(NULL);
   }
   warn_intent(path, nim->intent_code, &r->info);
   RETURN(r);
}

/* Bypass nifti_read_buffer's replacement of nonfinite samples with zero.
   Byte swap bounded chunks before interpreting the numeric datatype. */
static int read_samples(CiftiReader *r, int64_t first, int64_t count, float *out,
                        int32_t *keys, double *values)
{
   nifti_image *nim;
   int64_t offset;
   size_t left, map = 0;
   enum { CHUNK = 8192 };
   union {
      double d[CHUNK];
      float f[CHUNK];
      int32_t i[CHUNK];
      uint32_t u[CHUNK];
      int16_t s[CHUNK];
      uint16_t us[CHUNK];
      int8_t b[CHUNK];
      uint8_t ub[CHUNK];
   } raw;
   if (!r || !r->info.can_read || (r->info.tables ? !keys : (!out && !values)) ||
       first < 0 || count < 1 || count > r->nim->nvox - first) return 0;
   nim = r->nim;
   if (keys) map = first % nim->nu;
   if ((uint64_t)count > SIZE_MAX / (values ? sizeof(*values) : sizeof(*out)))
      return 0;
   offset = nim->iname_offset + first * nim->nbyper;
   if ((znz_off_t)offset != offset || znzseek(r->fp, (znz_off_t)offset, SEEK_SET) < 0 ||
       znztell(r->fp) != offset)
      return 0;
   left = count;
   while (left) {
      int i, n = left > CHUNK ? CHUNK : (int)left;
      size_t bytes = (size_t)n * nim->nbyper;
      if (bytes > sizeof(raw) || znzread(&raw, 1, bytes, r->fp) != bytes) {
         ERROR_message("Incomplete or unsupported CIFTI payload\n");
         return 0;
      }
      if (nim->nbyper > 1 && nim->byteorder != nifti_short_order())
         nifti_swap_Nbytes(n, nim->nbyper, &raw);
      for (i = 0; i < n; i++) {
         double v, scaled;
         switch (nim->datatype) {
            case DT_FLOAT32: v = raw.f[i]; break;
            case DT_FLOAT64: v = raw.d[i]; break;
            case DT_INT32:   v = raw.i[i]; break;
            case DT_UINT32:  v = raw.u[i]; break;
            case DT_INT16:   v = raw.s[i]; break;
            case DT_UINT16:  v = raw.us[i]; break;
            case DT_INT8:    v = raw.b[i]; break;
            case DT_UINT8:   v = raw.ub[i]; break;
            default:
               ERROR_message("Unsupported NIfTI datatype %d\n", nim->datatype);
               return 0;
         }
         scaled = nim->scl_slope ? v*nim->scl_slope + nim->scl_inter : v;
         if (keys) {
            const CiftiLabelTable *table = r->info.tables + map;
            CiftiLabel label = {0};
            /* Validate before narrowing. A float32 intermediate would
               alias distinct int32 keys above 2^24. */
            if (!isfinite(scaled) || scaled < INT32_MIN || scaled > INT32_MAX ||
                trunc(scaled) != scaled) {
               ERROR_message("Invalid label value %.17g in map %zu\n", scaled, map);
               return 0;
            }
            label.key = (int32_t)scaled;
            if (!bsearch(&label, table->entries, table->count, sizeof(label), by_key)) {
               ERROR_message("Unknown label key %d in map %zu\n", label.key, map);
               return 0;
            }
            *keys++ = label.key;
            if (++map == (size_t)nim->nu) map = 0;
            continue;
         }
         if (isfinite(v) && (!isfinite(scaled) || (out && fabs(scaled) > FLT_MAX))) {
            ERROR_message("Scaled CIFTI value exceeds output range\n");
            return 0;
         }
         if (values) *values++ = scaled;
         else *out++ = (float)scaled;
      }
      left -= n;
   }
   return 1;
}

/* Read complete axis-0 vectors, converting axis-1 indices to sample offsets. */
static int read_rows(CiftiReader *r, int first, int count, float *out,
                     int32_t *keys, double *values)
{
   if (!r || first < 0 || count < 1 || count > r->info.size[1] - first) return 0;
   return read_samples(r, first*r->nim->nu, count*r->nim->nu, out, keys, values);
}

int cifti_read_rows(CiftiReader *r, int first, int count, float *out)
{
   return read_rows(r, first, count, out, NULL, NULL);
}

int cifti_read_label_rows(CiftiReader *r, int first, int count, int32_t *out)
{
   return read_rows(r, first, count, NULL, out, NULL);
}

/* Gather a range of dense targets for selected parcels or dconn seeds.
   Axis 1 gives contiguous vectors. Axis 0 interleaves maps at each target. */
static int read_maps(CiftiReader *r, int axis, const int *indices, int count,
                     int first, int targets, float *out)
{
   int i, j, width = r->info.size[0], ok = 1;
   if (!r->info.can_read || !out || count < 1 || first < 0 || targets < 1 ||
       targets > r->info.size[1-axis] - first ||
       (uint64_t)targets * count > SIZE_MAX / sizeof(float)) return 0;
   if (indices) {
      for (i = 0; i < count; i++)
         if (indices[i] < 0 || indices[i] >= r->info.size[axis]) return 0;
   } else if (count != r->info.size[axis]) return 0;
   if (axis) {
      float *block;
      if (count == 1) {
         int index = indices ? indices[0] : 0;
         return read_samples(r, (int64_t)index*width + first, targets, out, NULL, NULL);
      }
      block = calloc(targets, sizeof(float));
      if (!block) return 0;
      for (i = 0; ok && i < count; i++) {
         int index = indices ? indices[i] : i;
         ok = read_samples(r, (int64_t)index*width + first, targets, block, NULL, NULL);
         for (j = 0; ok && j < targets; j++) out[(size_t)j*count+i] = block[j];
      }
      free(block);
   } else if (!indices) {
      return cifti_read_rows(r, first, targets, out);
   } else {
      /* Narrow only selected values. Other columns may contain finite
         doubles outside the range of a float32 output. */
      double *block;
      int start, rows = 524288 / width; /* 4 MiB, or at least one vector */
      if (rows < 1) rows = 1;
      if (rows > targets) rows = targets;
      block = calloc((size_t)rows*width, sizeof(double));
      if (!block) return 0;
      for (start = 0; ok && start < targets; ) {
         int n = targets-start < rows ? targets-start : rows;
         ok = read_rows(r, first+start, n, NULL, NULL, block);
         for (j = 0; ok && j < n; j++)
            for (i = 0; i < count; i++) {
               double value = block[(size_t)j*width+indices[i]];
               if (isfinite(value) && fabs(value) > FLT_MAX) {
                  ERROR_message("Selected value exceeds float32 range\n");
                  ok = 0;
                  break;
               }
               out[(size_t)(start+j)*count+i] = (float)value;
            }
         start += n;
      }
      free(block);
   }
   return ok;
}

int cifti_read_seeds(CiftiReader *r, int axis, const int *indices, int count, float *out)
{
   if (!r || strcmp(r->info.type, "dconn") || !indices || (axis != 0 && axis != 1))
      return 0;
   return read_maps(r, axis, indices, count, 0, r->info.size[1-axis], out);
}

int cifti_read_parcel_maps(CiftiReader *r, const int *indices, int count,
                           int first, int nloc, float *out)
{
   int axis = r ? mixed_parcel_axis(&r->info) : -1;
   if (axis < 0) return 0;
   return read_maps(r, axis, indices, count, first, nloc, out);
}

#ifndef CIFTI_READER_ONLY
#include <gifti_io.h>
#include <sys/stat.h>
#include <unistd.h>

/* Use concise labels for ordinary coordinates, with more digits if
   adjacent values would round together. The caller supplies the buffer
   for generated names. Existing scalar and label names remain borrowed. */
enum { COORD_NAME_SIZE = 64 };
static const char *map_name(const CiftiInfo *c, int index, char *buffer)
{
   double value;
   int precision;
   if (c->names) return c->names[index];
   value = series_coordinate(c, index);
   precision = fabs(c->step) <= fabs(value)*1e-11 ? 17 : 12;
   snprintf(buffer, COORD_NAME_SIZE, "%.*g_%s", precision, value == 0 ? 0.0 : value,
            series_suffix(c));
   return buffer;
}

/* Report a dense domain and return its expanded size per map. */
static double show_domain(const CiftiAxis *c)
{
   int i, j;
   double expanded = 0;
   for (i = 0; i < c->nmodels; i++) {
      const CiftiModel *m = &c->models[i];
      printf("%s: offset %d, %d", m->structure, m->offset, m->count);
      if (m->vertices) printf(" of %d vertices\n", m->vertices);
      else printf(" voxels\n");
      expanded += m->vertices;
   }
   if (c->nvoxels) {
      printf("Volume: %d voxels on %d x %d x %d grid\nIJK to RAS+ (mm):\n",
             c->nvoxels, c->dims[0], c->dims[1], c->dims[2]);
      expanded += c->dims[0]*c->dims[1]*c->dims[2];
      for (i = 0; i < 4; i++) {
         for (j = 0; j < 4; j++) printf(" %12.8g", c->affine[i][j]);
         putchar('\n');
      }
   }
   return expanded;
}

/* Report XML mappings without reading the matrix. */
static void show_info(const CiftiInfo *c)
{
   ENTRY("show_info");
   int i;
   double expanded;
   int axis = mixed_parcel_axis(c);
   printf("CIFTI-2 %s\n", c->type);
   for (i = 0; i < 2; i++)
      printf("Axis %d: %s (%d)\n", i, c->axis[i], c->size[i]);
   printf("Stored datatype: %s\n", nifti_datatype_string(c->datatype));
   printf("Matrix payload: %" PRId64 " bytes (%.3f MiB uncompressed)\n",
          c->data_bytes, c->data_bytes/1048576.0);
   if (axis >= 0) {
      printf("Parcels: %d on axis %d (use -parcel_table for names and membership counts)\n",
             c->size[axis], axis);
      expanded = show_domain(c->mapping[1-axis]);
      if (c->can_split)
         printf("Export: %d scalar maps on %d dense locations, one map per parcel.\n"
                "Uncompressed data: %.3f MiB (float32, all parcels, excluding masks)\n",
                c->size[axis], c->size[1-axis], expanded*c->size[axis]*sizeof(float)/1048576.0);
      else printf("Inspection only. Unsupported datatype.\n");
      EXRETURN;
   }
   if (!strcmp(c->type, "pconn") || !strcmp(c->type, "dconn")) {
      printf("Matrix: %d rows x %d columns\nSame mapping: %s\n", c->size[0], c->size[1],
             c->same_mapping < 0 ? "unknown" : c->same_mapping ? "yes" : "no");
      if (c->parcels) {
         printf("Export: labeled 1D or TSV, plus row and column parcel tables.\n");
      } else {
         for (i = 0; i < 2; i++) {
            printf("Axis %d (%s):\n", i, i ? "columns" : "rows");
            expanded = show_domain(c->mapping[i]);
            printf("Target size per seed on axis %d: %.3f MiB (float32, excluding masks)\n",
                   1-i, expanded*sizeof(float)/1048576.0);
         }
         printf("Seed extraction only. Use -seed_index, -seed_vertex or -seed_ijk.\n"
                "Default seed axis 1 reads contiguous maps. Axis 0 scans the matrix.\n");
      }
      EXRETURN;
   }
   if (time_series(c))
      printf("Series: start %.12g s, TR %.12g s\n", c->start, c->step);
   else if (c->unit)
      printf("Series: start %.12g  step %.12g %s\n", c->start, c->step, c->unit);
   if (series_suffix(c) && c->can_split) {
      char first[COORD_NAME_SIZE], last[COORD_NAME_SIZE];
      printf("Scalar maps: %s through %s (see P.maps.tsv for coordinates)\n",
             map_name(c, 0, first), map_name(c, c->size[0]-1, last));
   }
   if (c->names)
      for (i = 0; i < c->size[0]; i++) {
         printf("Map %d: %s", i, c->names[i]);
         if (c->tables) printf(" (%d labels)", c->tables[i].count);
         putchar('\n');
      }
   if (!strcmp(c->type, "sdseries"))
      for (i = 0; i < c->size[1]; i++)
         printf("Signal %d: %s\n", i, c->mapping[1]->names[i]);
   expanded = show_domain(c->mapping[1]);
   if (c->parcels)
      printf("Parcels: %d (use -parcel_table for names and membership counts)\n", c->nparcels);
   if (!c->can_split)
      printf("Inspection only. Unsupported mapping or series timing. See -help.\n");
   else if (c->parcels)
      printf("Matrix: %d %s x %d parcel columns\n", c->size[0],
             time_series(c) ? "time points" : c->tables ? "label maps" : "scalar maps",
             c->nparcels);
   else if (!strcmp(c->type, "sdseries"))
      printf("Matrix: %d %s x %d signal columns\n", c->size[0],
             time_series(c) ? "time points" : "scalar maps", c->size[1]);
   else
      printf("Uncompressed data: %.3f MiB (%s, excluding masks)\n",
             expanded * c->size[0] * sizeof(float) / 1048576.0,
             c->tables ? "int32" : "float32");
   EXRETURN;
}

typedef enum {
   INAME, TYPE, NMAP, NLOC, TR, TSTART, DATUM, STRUCTURE_LIST, NVOX,
   NSURF, NVERT, N3, D3, LABEL, NLABELS, NPARCEL, PARCELS,
   NROW, NCOL, ROW_TYPE, COL_TYPE, SAME_MAPPING, DATA_BYTES,
   SERIES_UNIT, SERIES_START, SERIES_STEP, NQUERY
} Query;

static const char *const queries[NQUERY] = {
   [INAME] = "-iname", [TYPE] = "-type", [NMAP] = "-nmap", [NLOC] = "-nloc",
   [TR] = "-tr", [TSTART] = "-tstart", [DATUM] = "-datum",
   [SERIES_UNIT] = "-series_unit", [SERIES_START] = "-series_start",
   [SERIES_STEP] = "-series_step",
   [STRUCTURE_LIST] = "-structures", [NVOX] = "-nvox", [NSURF] = "-nsurf",
   [NVERT] = "-nvert", [N3] = "-n3", [D3] = "-d3",
   [LABEL] = "-label", [NLABELS] = "-nlabels",
   [NPARCEL] = "-nparcel", [PARCELS] = "-parcels",
   [NROW] = "-nrow", [NCOL] = "-ncol", [ROW_TYPE] = "-row_type", [COL_TYPE] = "-col_type",
   [SAME_MAPPING] = "-same_mapping", [DATA_BYTES] = "-data_bytes"
};

static const Query default_fields[] = { INAME, TYPE, NMAP, NLOC, TR, NVOX };

/* Column i of the affine is the displacement for a unit step on that
   grid axis. Its length in mm is also the split NIfTI's voxel size. */
static double voxel_size(const CiftiAxis *c, int i)
{
   return hypot(hypot(c->affine[0][i], c->affine[1][i]), c->affine[2][i]);
}

/* Keep filenames and map names in one TSV cell, even when they contain
   control characters or the list delimiter. */
static void print_field_text(const char *s)
{
   for (; *s; s++) {
      switch (*s) {
         case '\t': fputs("\\t", stdout); break;
         case '\r': fputs("\\r", stdout); break;
         case '\n': fputs("\\n", stdout); break;
         case '|': case '\\': putchar('\\'); putchar(*s); break;
         default: putchar(*s);
      }
   }
}

/* Print one query. Grid queries always occupy three columns, including
   on a surface-only file or a failed input in a multi-file table. */
static void show_field(const CiftiInfo *c, const char *path, Query field)
{
   int i, count = 0, axis;
   const CiftiAxis *dense, *parcels;
   if (!c && field != INAME) {
      fputs(field == N3 || field == D3 ? "NA\tNA\tNA" : "NA", stdout);
      return;
   }
   /* Keep raw matrix queries in XML order. Mixed connectivity exports
      maps on the dense domain whichever way the matrix is stored. */
   axis = c ? mixed_parcel_axis(c) : -1;
   dense = c ? c->mapping[axis == 1 ? 0 : 1] : NULL;
   parcels = c ? c->mapping[axis == 0 ? 0 : 1] : NULL;
   if (axis >= 0 && field == LABEL) field = PARCELS;
   switch (field) {
      case INAME: print_field_text(path); break;
      case TYPE: printf("%s", c->type); break;
      case DATUM: printf("%s", nifti_datatype_string(c->datatype)); break;
      case NMAP: printf("%d", axis >= 0 ? parcels->length : c->size[0]); break;
      case NLOC: printf("%d", dense->length); break;
      case NROW: printf("%d", c->size[0]); break;
      case NCOL: printf("%d", c->size[1]); break;
      case ROW_TYPE: printf("%s", c->axis[0]); break;
      case COL_TYPE: printf("%s", c->axis[1]); break;
      case SAME_MAPPING:
         if (c->same_mapping < 0) printf("NA");
         else printf("%d", c->same_mapping);
         break;
      case DATA_BYTES: printf("%" PRId64, c->data_bytes); break;
      case NPARCEL:
         if (parcels->parcels) printf("%d", parcels->nparcels);
         else printf("NA");
         break;
      case PARCELS:
         if (!parcels->parcels) printf("NA");
         for (i = 0; i < parcels->nparcels; i++) {
            if (i) putchar('|');
            print_field_text(parcels->parcels[i].name);
         }
         break;
      case SERIES_UNIT:
         print_field_text(c->unit ? c->unit : "NA");
         break;
      case SERIES_START:
      case SERIES_STEP:
      case TR:
      case TSTART:
         if (!c->unit || ((field == TR || field == TSTART) && !time_series(c)))
            printf("NA");
         else printf("%.12g", field == TR || field == SERIES_STEP ? c->step : c->start);
         break;
      case STRUCTURE_LIST:
         if (!dense->nmodels) printf("NA");
         for (i = 0; i < dense->nmodels; i++)
            printf("%s%s", i ? "|" : "", dense->models[i].structure);
         break;
      case NVOX: printf("%d", dense->nvoxels); break;
      case NSURF:
      case NVERT:
         if (!dense->nmodels) { printf("NA"); break; }
         for (i = 0; i < dense->nmodels; i++)
            if (dense->models[i].vertices)
               count += field == NSURF ? 1 : dense->models[i].count;
         printf("%d", count);
         break;
      case N3:
      case D3:
         for (i = 0; i < 3; i++) {
            if (i) putchar('\t');
            if (!dense->nvoxels) printf("NA");
            else if (field == N3) printf("%d", dense->dims[i]);
            else printf("%.12g", voxel_size(dense, i));
         }
         break;
      case LABEL:
      case NLABELS: {
         const CiftiAxis *maps = c->mapping[!strcmp(c->type, "sdseries") ? 1 : 0];
         if (field == LABEL && !maps->names && series_suffix(c) &&
             isfinite(series_coordinate(c, c->size[0]-1))) {
            char buffer[COORD_NAME_SIZE];
            for (i = 0; i < c->size[0]; i++)
               printf("%s%s", i ? "|" : "", map_name(c, i, buffer));
         } else if (!maps->names || (field == NLABELS && !maps->tables)) printf("NA");
         else for (i = 0; i < maps->length; i++) {
            if (i) putchar('|');
            if (field == LABEL) print_field_text(maps->names[i]);
            else printf("%d", maps->tables[i].count);
         }
         break;
      }
      case NQUERY: break;
   }
}

/* A NULL path requests the header. Preserve the user's column order. */
static void show_row(const Query *fields, int n, const char *path, const CiftiInfo *c)
{
   ENTRY("show_row");
   int i;
   for (i = 0; i < n; i++) {
      Query q = fields[i];
      if (i) putchar('\t');
      if (path) show_field(c, path, q);
      else if (q == N3) fputs("ni\tnj\tnk", stdout);
      else if (q == D3) fputs("di\tdj\tdk", stdout);
      else fputs(queries[q]+1, stdout);
   }
   putchar('\n');
   EXRETURN;
}

typedef enum {
   METRIC, SURFACE_ROI, VOL_DATA, VOL_ROI, STRUCTURES, TABLE, LABEL_TSV,
   MATRIX_DATA, PARCEL_TABLE, SCALAR_TABLE, MAP_TABLE, TIMING_TABLE,
   ROW_TABLE, COLUMN_TABLE, SEED_TABLE
} Kind;

static int add_number(giiMetaData *meta, const char *name, double value)
{
   char buf[64];
   snprintf(buf, sizeof(buf), "%.15g", value);
   return gifti_add_to_meta(meta, name, buf, 1) == 0;
}

/* Transform CIFTI_STRUCTURE_CORTEX_LEFT to the GIFTI value CortexLeft. */
static char *anatomical_name(const char *structure)
{
   char *name = strdup(structure), *dest = name;
   int initial = 1;
   if (!name) return NULL;
   while (*structure) {
      if (*structure == '_') initial = 1;
      else {
         *dest++ = initial ? *structure : tolower((unsigned char)*structure);
         initial = 0;
      }
      structure++;
   }
   *dest = '\0';
   return name;
}

/* Present dconn seeds and mixed connectivity in dscalar layout. */
typedef struct {
   CiftiReader *reader;
   const CiftiInfo *info;
   float *selected;        /* cached dconn seeds or compressed pdconn maps */
   const int *parcels;     /* NULL for all parcels in input order */
} DenseSource;

static int dense_rows(const DenseSource *src, int first, int count, float *out)
{
   size_t maps = src->info->size[0];
   if (!src->selected) {
      if (mixed_parcel_axis(&src->reader->info) >= 0)
         return cifti_read_parcel_maps(src->reader, src->parcels, (int)maps, first, count, out);
      return cifti_read_rows(src->reader, first, count, out);
   }
   memcpy(out, src->selected + first*maps, count*maps*sizeof(float));
   return 1;
}

/* Transpose short blocks from location-major input to GIFTI DataArrays.
   gifti_create_image zero-fills omitted vertices. Keep only one surface
   in memory at a time. */
static int fill_surface(const DenseSource *src, const CiftiModel *m, gifti_image *g)
{
   int start, i, t, nmap = g->numDA;
   int rows = 1048576 / nmap; /* target 4 MiB of floats, at least one row */
   float *block;
   if (rows < 1) rows = 1;
   if (rows > m->count) rows = m->count;
   block = calloc(rows, nmap * sizeof(float));
   if (!block) return 0;
   for (start = 0; start < m->count; ) {
      int n = m->count - start;
      if (n > rows) n = rows;
      if (!dense_rows(src, m->offset + start, n, block)) {
         free(block);
         return 0;
      }
      for (t = 0; t < nmap; t++) {
         float *values = g->darray[t]->data;
         for (i = 0; i < n; i++)
            values[m->index[start+i]] = block[(size_t)i*nmap+t];
      }
      start += n;
   }
   free(block);
   return 1;
}

/* The bundled GIFTI writer does not propagate every stream error. Check
   that it wrote the closing tag before publishing a staged file. */
static int gifti_complete(const char *path)
{
   char tail[64] = {0};
   FILE *fp = fopen(path, "rb");
   int ok;
   if (!fp) return 0;
   ok = !fseek(fp, -63, SEEK_END) && fread(tail, 1, 63, fp) == 63 &&
        strstr(tail, "</GIFTI>") != NULL;
   fclose(fp);
   return ok;
}

/* GIFTI and AFNI use one label table per dataset. A separate output
   for each map preserves conflicting keys, even when names coincide. */
typedef struct {
   int map, count;
   const char *name;
   const CiftiLabelTable *table;
   const int32_t *keys;    /* first sample of this map, stride size[0] */
   int32_t background;
   CiftiLabel extra;
} LabelMap;

/* Prefer the Workbench unassigned name, then a unique transparent key.
   With no clear background, reserve the first unused nonnegative key
   only if the selected components actually have holes. */
static void prepare_map(LabelMap *out, const CiftiInfo *c, int map,
                        const int32_t *keys, int padding)
{
   int i, transparent = 0;
   int32_t unused = 0;
   out->table = c->tables + map;
   out->name = c->names[map];
   out->count = out->table->count;
   out->keys = keys + map;
   if (!padding) return;
   for (i = 0; i < out->count; i++) {
      const CiftiLabel *e = out->table->entries + i;
      if (!strcmp(e->name, "???")) {
         out->background = e->key;
         return;
      }
      if (e->rgba[3] == 0) {
         out->background = e->key;
         transparent++;
      }
      if (e->key == unused) unused++;
   }
   if (transparent == 1) return;
   out->background = out->extra.key = unused;
   out->extra.name = "???";
   out->count++;
   INFO_message("Map %d: adding transparent key %d for padding", map, unused);
}

static const CiftiLabel *map_entry(const LabelMap *map, int i)
{
   return i < map->table->count ? map->table->entries + i : &map->extra;
}

/* Scatter matrix locations to int32 output, preserving sparse signed
   keys. A NULL surface selects all voxel models in the original grid. */
static void fill_labels(const CiftiInfo *c, const LabelMap *map,
                        const CiftiModel *surface, int32_t *data, int length)
{
   int i, j;
   for (i = 0; i < length; i++) data[i] = map->background;
   for (i = 0; i < c->nmodels; i++) {
      const CiftiModel *m = c->models + i;
      if (surface ? m != surface : m->vertices != 0) continue;
      for (j = 0; j < m->count; j++)
         data[m->index[j]] = map->keys[(size_t)(m->offset + j)*c->size[0]];
   }
}

/* gifti_io wraps names in CDATA. Split any embedded terminator across
   adjacent CDATA sections so XML readers recover the original text.
   The caller owns the returned copy. */
static char *gifti_text(const char *text)
{
   const char *end = strstr(text, "]]>");
   char *out = NULL;
   size_t len = 0;
   int ok;
   FILE *fp;
   if (!end) return strdup(text);
   fp = open_memstream(&out, &len);
   if (!fp) return NULL;
   do {
      fwrite(text, 1, end - text, fp);
      fputs("]]]]><![CDATA[>", fp);
      text = end + 3;
      end = strstr(text, "]]>");
   } while (end);
   fputs(text, fp);
   ok = !ferror(fp);
   if (fclose(fp) || !ok) { free(out); return NULL; }
   return out;
}

/* Copy all entries, including unused labels and any padding key, into
   an empty GIFTI table. The image owns the arrays and label strings.
   Only the GIFTI copy uses float RGBA. Keys stay signed integers. */
static int set_gifti_labels(giiLabelTable *table, const LabelMap *map)
{
   int i, j;
   table->key = calloc(map->count, sizeof(*table->key));
   table->label = calloc(map->count, sizeof(*table->label));
   /* gifti_free_LabelTable frees these arrays only as a pair. */
   if (!table->key || !table->label) {
      free(table->key);
      free(table->label);
      table->key = NULL;
      table->label = NULL;
      return 0;
   }
   table->length = map->count;
   table->rgba = calloc(map->count, 4*sizeof(float));
   if (!table->rgba) return 0;
   for (i = 0; i < map->count; i++) {
      const CiftiLabel *e = map_entry(map, i);
      table->key[i] = e->key;
      table->label[i] = gifti_text(e->name);
      if (!table->label[i]) return 0;
      for (j = 0; j < 4; j++) table->rgba[(size_t)i*4+j] = (float)e->rgba[j];
   }
   return 1;
}

/* Write a full-mesh metric, single label map or coverage mask. TimeStep
   is in seconds at the image level, where AFNI and SUMA read it. */
static int write_surface(const DenseSource *src, const CiftiModel *m, int roi,
                         const LabelMap *map, const char *path)
{
   ENTRY("write_surface");
   const CiftiInfo *c = src->info;
   int n = roi || map ? 1 : c->size[0], t, ok;
   int intent = roi ? NIFTI_INTENT_SHAPE : map ? NIFTI_INTENT_LABEL :
                time_series(c) ? NIFTI_INTENT_TIME_SERIES : NIFTI_INTENT_NONE;
   gifti_image *g;
   char *name;
   if (m->vertices > INT_MAX / (int)sizeof(float)) RETURN(0);
   g = gifti_create_image(n, intent, map ? DT_INT32 : DT_FLOAT32, 1, &m->vertices, 1);
   if (!g) RETURN(0);
   name = anatomical_name(m->structure);
   ok = name && !gifti_add_to_meta(&g->meta, "AnatomicalStructurePrimary", name, 1);
   free(name);
   if (ok && !roi && time_series(c))
      ok = add_number(&g->meta, "TimeStep", c->step) &&
           add_number(&g->meta, "TimeStart", c->start);
   for (t = 0; ok && t < n; t++) {
      giiDataArray *da = g->darray[t];
      da->encoding = GIFTI_ENCODING_B64GZ;
      if (roi || !time_series(c)) {
         char buffer[COORD_NAME_SIZE];
         const char *label = roi ? "coverage" : map ? map->name : map_name(c, t, buffer);
         name = gifti_text(label);
         ok = name && !gifti_add_to_meta(&da->meta, "Name", name, 1);
         free(name);
      } else ok = add_number(&da->meta, "Name", c->start + t*c->step);
   }
   if (ok && map) {
      ok = set_gifti_labels(&g->labeltable, map);
      if (ok) fill_labels(c, map, m, g->darray[0]->data, m->vertices);
   } else if (ok && roi) {
      float *mask = g->darray[0]->data;
      for (t = 0; t < m->count; t++) mask[m->index[t]] = 1;
   } else if (ok) ok = fill_surface(src, m, g);
   if (ok) ok = !gifti_write_image(g, path, 1) && gifti_complete(path);
   gifti_free_image(g);
   RETURN(ok);
}

/* AFNI stores one serialized NIML table inside a quoted XML attribute
   value. The inner table therefore requires two passes of escaping. */
static void xml_string(FILE *fp, const char *s, int brick_name)
{
   for (; *s; s++) {
      switch (*s) {
         case '&': fputs("&amp;", fp); break;
         case '<': fputs("&lt;", fp); break;
         case '>': fputs("&gt;", fp); break;
         case '"': fputs("&quot;", fp); break;
         case '~':
            if (brick_name) {
               INFO_message("Replacing AFNI label separator '~' with '_'");
               fputc('_', fp);
            } else fputc(*s, fp);
            break;
         default: fputc(*s, fp);
      }
   }
}

/* Return a caller-owned AFNI key/name dictionary. Color information
   belongs in the accompanying Caret extension, not the two-string table. */
static char *value_label_dtable(const LabelMap *map)
{
   int i, ok;
   char *text = NULL;
   size_t size = 0;
   FILE *fp = open_memstream(&text, &size);
   if (!fp) return NULL;
   fprintf(fp, "<VALUE_LABEL_DTABLE ni_type=\"2*String\" ni_dimen=\"%d\">\n", map->count);
   for (i = 0; i < map->count; i++) {
      const CiftiLabel *e = map_entry(map, i);
      fprintf(fp, " \"%d\" \"", e->key);
      xml_string(fp, e->name, 0);
      fputs("\"\n", fp);
   }
   fputs("</VALUE_LABEL_DTABLE>", fp);
   ok = !ferror(fp);
   if (fclose(fp) || !ok) { free(text); return NULL; }
   return text;
}

/* The Caret NIfTI extension uses a GIFTI-style label table. Keep
   enough digits here for a double round trip, as in the TSV. */
static void label_table_xml(FILE *fp, const LabelMap *map)
{
   int i;
   fputs("<LabelTable>\n", fp);
   for (i = 0; i < map->count; i++) {
      const CiftiLabel *e = map_entry(map, i);
      fprintf(fp, "<Label Key=\"%d\" Red=\"%.17g\" Green=\"%.17g\" "
                  "Blue=\"%.17g\" Alpha=\"%.17g\">", e->key,
              e->rgba[0], e->rgba[1], e->rgba[2], e->rgba[3]);
      xml_string(fp, e->name, 0);
      fputs("</Label>\n", fp);
   }
   fputs("</LabelTable>\n", fp);
}

/* Caret extension 30, with a single zero-based volume index.
   See workbench/src/Files/CaretVolumeExtension.cxx. */
static void caret_xml(FILE *fp, const LabelMap *map)
{
   fputs("<CaretExtension><VolumeInformation Index=\"0\"><GuiLabel>", fp);
   xml_string(fp, map->name, 0);
   fputs("</GuiLabel>\n", fp);
   label_table_xml(fp, map);
   fputs("<VolumeType>Label</VolumeType>\n"
         "</VolumeInformation></CaretExtension>\n", fp);
}

/* A scalar bucket carries all map names. Each label volume carries one
   name and two complementary representations of its label table. */
static int add_label_extension(nifti_image *nim, const CiftiInfo *c,
                               const LabelMap *map, int code)
{
   char *xml = NULL;
   size_t len = 0;
   FILE *fp = open_memstream(&xml, &len);
   int i, ok = 1;
   if (!fp) return 0;
   fputs("<?xml version='1.0' ?>\n", fp);
   if (code == NIFTI_ECODE_CARET) caret_xml(fp, map);
   else {
      fputs("<AFNI_attributes ni_form=\"ni_group\">\n"
            "<AFNI_atr ni_type=\"String\" ni_dimen=\"1\" atr_name=\"BRICK_LABS\">\n \"", fp);
      for (i = 0; i < (map ? 1 : c->size[0]); i++) {
         char buffer[COORD_NAME_SIZE];
         xml_string(fp, map ? map->name : map_name(c, i, buffer), 1);
         fputc('~', fp);
      }
      fputs("\"\n</AFNI_atr>\n", fp);
      if (map) {
         char *dt = value_label_dtable(map);
         ok = dt != NULL;
         fputs("<AFNI_atr ni_type=\"String\" ni_dimen=\"1\" atr_name=\"VALUE_LABEL_DTABLE\">\n \"", fp);
         if (dt) xml_string(fp, dt, 0);
         free(dt);
         fputs("\"\n</AFNI_atr>\n"
               "<AFNI_atr ni_type=\"int\" ni_dimen=\"1\" atr_name=\"INT_CMAP\">1</AFNI_atr>\n", fp);
      }
      fputs("</AFNI_attributes>\n", fp);
   }
   ok = ok && !ferror(fp);
   if (fclose(fp) || len > INT_MAX - 32) ok = 0;
   if (ok) ok = !nifti_add_extension(nim, xml, (int)len+1, code);
   free(xml);
   return ok;
}

/* Quote raw metadata so embedded delimiters and quotes round-trip. */
static void tsv_text(FILE *fp, const char *name)
{
   const char *s;
   fputc('"', fp);
   for (s = name; *s; s++) {
      if (*s == '"') fputc('"', fp);
      fputc(*s, fp);
   }
   fputc('"', fp);
}

/* Use normalized channels and keep their precision across applications. */
static void label_tsv_row(FILE *fp, const CiftiLabel *e)
{
   fprintf(fp, "%d\t", e->key);
   tsv_text(fp, e->name);
   fprintf(fp, "\t%.17g\t%.17g\t%.17g\t%.17g\n",
           e->rgba[0], e->rgba[1], e->rgba[2], e->rgba[3]);
}

static const char *label_columns = "Key\tName\tRed\tGreen\tBlue\tAlpha\n";

/* Report the original tables before any padding key is introduced. */
static int write_label_tables(FILE *fp, const CiftiInfo *c)
{
   int i, j;
   if (!c->tables) {
      ERROR_message("No label tables on axis 0 of %s input", c->type);
      return 0;
   }
   fprintf(fp, "Map\t%s", label_columns);
   for (i = 0; i < c->size[0]; i++) {
      for (j = 0; j < c->tables[i].count; j++) {
         fprintf(fp, "%d\t", i);
         label_tsv_row(fp, c->tables[i].entries + j);
      }
   }
   return !ferror(fp);
}

static int write_labels_tsv(const LabelMap *map, const char *path)
{
   int i, ok;
   FILE *fp = fopen(path, "w");
   if (!fp) return 0;
   fputs(label_columns, fp);
   for (i = 0; i < map->count; i++) label_tsv_row(fp, map_entry(map, i));
   ok = !ferror(fp);
   return !fclose(fp) && ok;
}

/* Mixed connectivity keeps both output map and original parcel index.
   With no selection this also provides the complete -parcel_table. */
static int parcel_table(FILE *fp, const CiftiInfo *info, int axis,
                        const int *indices, int count)
{
   int i, mixed = mixed_parcel_axis(info);
   const CiftiAxis *c = info->mapping[mixed >= 0 ? mixed : axis];
   if (!c->parcels) {
      ERROR_message("No parcel mapping on axis %d of %s input", axis, info->type);
      return 0;
   }
   if (!indices) count = c->nparcels;
   fprintf(fp, "%s\tParcel\tNvertices\tNvoxels\n",
           mixed >= 0 ? "Map\tIndex" : axis ? "Column" : "Row");
   for (i = 0; i < count; i++) {
      int index = indices ? indices[i] : i;
      const CiftiParcel *p = c->parcels + index;
      if (mixed >= 0) fprintf(fp, "%d\t", i);
      fprintf(fp, "%d\t", index);
      tsv_text(fp, p->name);
      fprintf(fp, "\t%d\t%d\n", p->nvertices, p->nvoxels);
   }
   return !ferror(fp);
}

/* AFNI's 1D reader splits labels at semicolons and normalizes whitespace.
   Escape delimiters and ambiguous whitespace in both matrix headers.
   The companion tables always contain the original XML names. */
static void matrix_label(FILE *fp, const char *name)
{
   const unsigned char *s = (const unsigned char *)name;
   for (; *s; s++) {
      if (strchr(";\"%", *s) || *s < ' ' ||
          (*s == ' ' && (s == (const unsigned char *)name || !s[1] || s[1] == ' ')))
         fprintf(fp, "%%%02X", (unsigned)*s);
      else fputc(*s, fp);
   }
}

/* Each axis-1 column is contiguous on disk. Transpose during printing.
   Keep exact, validated int32 label keys and use doubles for other data. */
static int write_text_matrix(FILE *fp, CiftiReader *r, int tsv)
{
   const CiftiInfo *c = &r->info;
   const CiftiAxis *columns = c->mapping[1];
   size_t rows = c->size[0];
   int col, row, ncol = columns->length;
   double *data = NULL;
   int32_t *keys = NULL;
   if (c->tables) {
      if ((uint64_t)ncol * rows > SIZE_MAX / sizeof(*keys)) return 0;
      keys = calloc(rows * ncol, sizeof(*keys));
      if (!keys || !cifti_read_label_rows(r, 0, ncol, keys)) {
         free(keys);
         return 0;
      }
   } else {
      if ((uint64_t)ncol * rows > SIZE_MAX / sizeof(*data)) return 0;
      data = calloc(rows * ncol, sizeof(*data));
      if (!data || !read_rows(r, 0, ncol, NULL, NULL, data)) {
         free(data);
         return 0;
      }
   }
   if (!tsv) fputs("# ColumnLabels = \"", fp);
   for (col = 0; col < ncol; col++) {
      if (col) fputs(tsv ? "\t" : " ; ", fp);
      matrix_label(fp, columns->parcels ? columns->parcels[col].name : columns->names[col]);
   }
   fputs(tsv ? "\n" : "\"\n", fp);
   if (!tsv && time_series(c))
      fprintf(fp, "# RowTR = \"%.17g\"\n# CIFTISeriesStart = \"%.17g\"\n", c->step, c->start);
   if (!tsv && !time_series(c)) {
      fputs("# RowLabels = \"", fp);
      for (row = 0; row < c->size[0]; row++) {
         char buffer[COORD_NAME_SIZE];
         if (row) fputs(" ; ", fp);
         matrix_label(fp, c->mapping[0]->parcels ? c->mapping[0]->parcels[row].name
                                                  : map_name(c, row, buffer));
      }
      fputs("\"\n", fp);
   }
   for (row = 0; row < c->size[0] && !ferror(fp); row++) {
      for (col = 0; col < ncol; col++) {
         if (col) fputc('\t', fp);
         if (keys) fprintf(fp, "%" PRId32, keys[col*rows + row]);
         else fprintf(fp, "%.17g", data[col*rows + row]);
      }
      fputc('\n', fp);
   }
   free(keys);
   free(data);
   return !ferror(fp);
}

/* Keep the numeric columns identical between formats. TSV has no
   comment header, so series timing is stored separately in that case. */
static int write_matrix_file(CiftiReader *r, Kind kind, int tsv, const char *path,
                             const int *indices, int count)
{
   ENTRY("write_matrix_file");
   const CiftiInfo *c = &r->info;
   int i, ok = 1;
   FILE *fp = fopen(path, "w");
   if (!fp) RETURN(0);
   if (kind == MATRIX_DATA) ok = write_text_matrix(fp, r, tsv);
   else if (kind == PARCEL_TABLE || kind == COLUMN_TABLE || kind == ROW_TABLE)
      ok = parcel_table(fp, c, kind == ROW_TABLE ? 0 : 1, indices, count);
   else if (kind == LABEL_TSV)
      ok = write_label_tables(fp, c);
   else if (kind == TIMING_TABLE)
      fprintf(fp, "StartSeconds\tTRSeconds\n%.17g\t%.17g\n", c->start, c->step);
   else if (kind == MAP_TABLE && series_suffix(c)) {
      /* Preserve the signed step even for a single sample. Row zero
         records the series start. The human-readable labels can round. */
      char buffer[COORD_NAME_SIZE];
      fputs("Row\tMap\tValue\tUnit\tStep\n", fp);
      for (i = 0; i < c->size[0] && !ferror(fp); i++) {
         fprintf(fp, "%d\t", i);
         tsv_text(fp, map_name(c, i, buffer));
         fprintf(fp, "\t%.17g\t%s\t%.17g\n", series_coordinate(c, i), c->unit, c->step);
      }
   } else {
      const CiftiAxis *axis = c->mapping[kind == SCALAR_TABLE ? 1 : 0];
      fputs(kind == SCALAR_TABLE ? "Column\tScalar\n" : "Row\tMap\n", fp);
      for (i = 0; i < axis->length; i++) {
         fprintf(fp, "%d\t", i);
         tsv_text(fp, axis->names[i]);
         fputc('\n', fp);
      }
   }
   ok = ok && !ferror(fp);
   RETURN(!fclose(fp) && ok);
}

/* Preserve the complete affine in the sform, including shear. There is
   no template identifier or independent qform in the CIFTI volume map.
   Follow AFNI's singleton time dimension convention for scalar buckets. */
static nifti_image *volume_header(const CiftiInfo *c, Kind kind, const LabelMap *map,
                                  const char *path)
{
   int i, series = kind == VOL_DATA && time_series(c);
   int maps = kind == VOL_DATA && !map ? c->size[0] : 1;
   int64_t dims[8] = {series ? 4 : maps > 1 ? 5 : 3,
                      c->dims[0], c->dims[1], c->dims[2],
                      series ? maps : 1, series ? 1 : maps, 1, 1};
   int dtype = kind == VOL_ROI ? DT_UINT8 : (kind == STRUCTURES || map) ? DT_INT32 : DT_FLOAT32;
   nifti_image *nim = nifti_make_new_nim(dims, dtype, 0);
   if (!nim) return NULL;
   nim->nifti_type = NIFTI_FTYPE_NIFTI1_1;
   for (i = 1; i <= dims[0]; i++)
      if (dims[i] > INT16_MAX) nim->nifti_type = NIFTI_FTYPE_NIFTI2_1;
   nim->sform_code = NIFTI_XFORM_ALIGNED_ANAT;
   nim->qform_code = 0;
   nim->xyz_units = NIFTI_UNITS_MM;
   memcpy(nim->sto_xyz.m, c->affine, sizeof(c->affine));
   nim->sto_ijk = nifti_dmat44_inverse(nim->sto_xyz);
   for (i = 0; i < 3; i++)
      nim->pixdim[i+1] = voxel_size(c->mapping[1], i);
   nim->dx = nim->pixdim[1];
   nim->dy = nim->pixdim[2];
   nim->dz = nim->pixdim[3];
   if (series) {
      if (c->step > FLT_MAX || c->step < FLT_MIN || fabs(c->start) > FLT_MAX)
         nim->nifti_type = NIFTI_FTYPE_NIFTI2_1;
      nim->time_units = NIFTI_UNITS_SEC;
      nim->dt = nim->pixdim[4] = c->step;
      nim->toffset = c->start;
      nim->intent_code = NIFTI_INTENT_TIME_SERIES;
   }
   if (kind == STRUCTURES || map) nim->intent_code = NIFTI_INTENT_LABEL;
   if ((kind == VOL_DATA && !series && !add_label_extension(nim, c, map, NIFTI_ECODE_AFNI)) ||
       (map && !add_label_extension(nim, c, map, NIFTI_ECODE_CARET)) ||
       nifti_set_filenames(nim, path, 0, 1)) {
      nifti_image_free(nim);
      return NULL;
   }
   return nim;
}

/* Scatter one 3D brick at a time. Label maps use the prevalidated
   int32 matrix, while other data need only the compact voxel rows. */
static int write_volume(const DenseSource *src, Kind kind, const LabelMap *map,
                        const char *path)
{
   ENTRY("write_volume");
   const CiftiInfo *c = src->info;
   int i, j, t, nmap = c->size[0], ok = 1;
   int nxyz = c->dims[0]*c->dims[1]*c->dims[2];
   float *values = NULL;
   void *brick;
   znzFile fp = NULL;
   nifti_image *nim = volume_header(c, kind, map, path);
   if (!nim) RETURN(0);
   brick = calloc(nxyz, nim->nbyper);
   if (kind == VOL_DATA && !map) {
      size_t row = 0;
      values = calloc(c->nvoxels, nmap*sizeof(float));
      ok = values != NULL;
      for (i = 0; ok && i < c->nmodels; i++) {
         const CiftiModel *m = &c->models[i];
         if (m->vertices) continue;
         ok = dense_rows(src, m->offset, m->count, values + row*nmap);
         row += m->count;
      }
   }
   /* Mode 2 writes header and extensions and leaves the data stream open. */
   if (ok && brick) fp = nifti_image_write_hdr_img(nim, 2, "wb");
   ok = fp != NULL;
   if (ok && map) {
      size_t bytes = (size_t)nxyz*sizeof(int32_t);
      fill_labels(c, map, NULL, brick, nxyz);
      ok = znzwrite(brick, 1, bytes, fp) == bytes;
   }
   for (t = 0; ok && !map && t < (kind == VOL_DATA ? nmap : 1); t++) {
      size_t row = 0, bytes = (size_t)nxyz*nim->nbyper;
      int id = 0;
      for (i = 0; i < c->nmodels; i++) {
         const CiftiModel *m = &c->models[i];
         if (m->vertices) continue;
         id++;
         for (j = 0; j < m->count; j++, row++) {
            int k = m->index[j];
            if (kind == VOL_ROI) ((uint8_t *)brick)[k] = 1;
            else if (kind == STRUCTURES) ((int32_t *)brick)[k] = id;
            else ((float *)brick)[k] = values[row*nmap+t];
         }
      }
      ok = znzwrite(brick, 1, bytes, fp) == bytes;
   }
   if (fp && znzclose(fp)) ok = 0;
   free(brick);
   free(values);
   nifti_image_free(nim);
   RETURN(ok);
}

static int write_table(const CiftiInfo *c, const char *path)
{
   int i, id = 0, ok;
   FILE *fp = fopen(path, "w");
   if (!fp) return 0;
   fprintf(fp, "ID\tStructure\n");
   for (i = 0; i < c->nmodels; i++)
      if (!c->models[i].vertices)
         fprintf(fp, "%d\t%s\n", ++id, c->models[i].structure);
   ok = !ferror(fp);
   return !fclose(fp) && ok;
}

typedef struct {
   Kind kind;
   const CiftiModel *surface;
   const LabelMap *map;
   char *path, *staged;
} Output;

typedef struct {
   enum { SEED_INDEX, SEED_VERTEX, SEED_IJK } kind;
   const char *structure;
   int coord[3];          /* index, full-mesh vertex or voxel IJK */
} Seed;

typedef struct {
   const char *name;      /* NULL selects by zero-based index */
   int index;
} ParcelChoice;

typedef struct {
   const char *input, *prefix;
   int surface_only, volume_only, labels, overwrite, tsv;
   int seed_axis, nseeds;
   Seed *seeds;
   int nchoices;
   ParcelChoice *choices;
} Options;

/* Resolve against the seed axis only. Reverse the lookup for index
   selectors so every sidecar row includes its anatomical coordinates. */
static int resolve_seed(const CiftiAxis *axis, Seed *seed, int *index, char **label)
{
   const int *dims = axis->dims;
   int i, j, value = seed->coord[0];
   if (seed->kind == SEED_IJK) {
      for (i = 0; i < 3; i++) if (seed->coord[i] >= dims[i]) return 0;
      value += dims[0]*(seed->coord[1] + dims[1]*seed->coord[2]);
   }
   for (i = 0; i < axis->nmodels; i++) {
      const CiftiModel *m = axis->models + i;
      size_t length;
      if (seed->kind == SEED_INDEX) {
         j = value - m->offset;
         if (j < 0 || j >= m->count) continue;
      } else {
         if (seed->kind == SEED_VERTEX && (!m->vertices || strcmp(m->structure, seed->structure)))
            continue;
         if (seed->kind == SEED_IJK && m->vertices) continue;
         for (j = 0; j < m->count && m->index[j] != value; j++) {}
         if (j == m->count) continue;
      }
      *index = m->offset+j;
      seed->structure = m->structure;
      length = strlen(m->structure) + 64;
      *label = malloc(length);
      if (!*label) return 0;
      value = m->index[j];
      if (m->vertices) {
         seed->kind = SEED_VERTEX;
         seed->coord[0] = value;
         snprintf(*label, length, "%s_vertex_%d", m->structure, value);
      } else {
         seed->kind = SEED_IJK;
         seed->coord[0] = value % dims[0];
         seed->coord[1] = (value/dims[0]) % dims[1];
         seed->coord[2] = value/dims[0]/dims[1];
         snprintf(*label, length, "%s_ijk_%d_%d_%d", m->structure,
                  seed->coord[0], seed->coord[1], seed->coord[2]);
      }
      return 1;
   }
   return 0;
}

/* Record the mapping from output map number to input seed location. */
static int write_seeds(const Options *opt, const int *indices,
                       char **names, const char *path)
{
   int i, ok;
   FILE *fp = fopen(path, "w");
   if (!fp) return 0;
   fputs("Map\tSeedAxis\tIndex\tStructure\tVertex\tI\tJ\tK\tLabel\n", fp);
   for (i = 0; i < opt->nseeds; i++) {
      const Seed *s = opt->seeds+i;
      fprintf(fp, "%d\t%d\t%d\t%s\t", i, opt->seed_axis, indices[i], s->structure);
      if (s->kind == SEED_VERTEX) fprintf(fp, "%d\tNA\tNA\tNA", s->coord[0]);
      else fprintf(fp, "NA\t%d\t%d\t%d", s->coord[0], s->coord[1], s->coord[2]);
      fprintf(fp, "\t%s\n", names[i]);
   }
   ok = !ferror(fp);
   return !fclose(fp) && ok;
}

/* In the temporary directory each file uses the same suffix as its
   destination. The file format libraries infer compression from it. */
static int plan_output(Output *out, const Options *opt, const char *dir,
                       Kind kind, const CiftiModel *surface, const LabelMap *map, int multi)
{
   const char *suffix[] = {
      [METRIC] = map ? ".label.gii" : ".func.gii", [SURFACE_ROI] = ".roi.shape.gii",
      [VOL_DATA] = ".nii.gz", [VOL_ROI] = ".roi.nii.gz", [STRUCTURES] = ".structures.nii.gz",
      [TABLE] = ".structures.tsv", [LABEL_TSV] = ".tsv",
      [MATRIX_DATA] = opt->tsv ? "tsv" : "1D", [PARCEL_TABLE] = "parcels.tsv",
      [SCALAR_TABLE] = "scalars.tsv", [MAP_TABLE] = "maps.tsv", [TIMING_TABLE] = "timing.tsv",
      [ROW_TABLE] = "rows.tsv", [COLUMN_TABLE] = "columns.tsv", [SEED_TABLE] = "seeds.tsv"
   };
   const char *part = surface ? surface->structure : kind == LABEL_TSV ? "labels" : "vol";
   char tag[32] = "";
   if (kind >= MATRIX_DATA) part = "";
   if (map && multi) snprintf(tag, sizeof(tag), "map%03d.", map->map);
   struct stat st;
   size_t len, path_len, staged_len;
   if (!strcmp(part, "CORTEX_LEFT")) part = "L";
   if (!strcmp(part, "CORTEX_RIGHT")) part = "R";
   len = strlen(tag) + strlen(part) + strlen(suffix[kind]) + 2;
   out->kind = kind;
   out->surface = surface;
   out->map = map;
   path_len = strlen(opt->prefix) + len;
   staged_len = strlen(dir) + len;
   out->path = malloc(path_len);
   if (!out->path) return 0;
   out->staged = malloc(staged_len);
   if (!out->staged) return 0;
   snprintf(out->path, path_len, "%s.%s%s%s", opt->prefix, tag, part, suffix[kind]);
   snprintf(out->staged, staged_len, "%s/%s%s%s", dir, tag, part, suffix[kind]);
   if (!lstat(out->path, &st)) {
      struct stat input;
      if (!opt->overwrite || !S_ISREG(st.st_mode) || stat(opt->input, &input) ||
          (st.st_dev == input.st_dev && st.st_ino == input.st_ino)) {
         ERROR_message("Refusing to replace %.4096s", out->path);
         return 0;
      }
   } else if (errno != ENOENT) {
      ERROR_message("%.4096s: %s", out->path, strerror(errno));
      return 0;
   }
   return 1;
}

/* Preflight the entire output set before reading samples. Publish only
   complete files from a private directory on the destination filesystem. */
static int split(CiftiReader *r, const Options *opt, const CiftiInfo *c, const int *indices)
{
   ENTRY("split");
   DenseSource src = {r, c, NULL, NULL};
   int mixed = mixed_parcel_axis(&r->info);
   int sdseries = !strcmp(c->type, "sdseries");
   int text_matrix = c->parcels || sdseries;
   int i, j, n = 0, ok = 1;
   size_t dir_len = strlen(opt->prefix) + sizeof(".tmp.XXXXXX");
   Output *files;
   char *dir;
   if (!c->can_split) {
      ERROR_message("Cannot export %s with this mapping or series timing. Try -info.", c->type);
      RETURN(0);
   }
   if (text_matrix && (opt->surface_only || opt->volume_only || opt->labels)) {
      ERROR_message("Surface and volume options require dense input");
      RETURN(0);
   }
   if (opt->tsv && !text_matrix) {
      ERROR_message("-tsv requires ptseries, sdseries, pscalar, plabel or pconn input");
      RETURN(0);
   }
   if ((opt->volume_only || opt->labels) && !c->nvoxels) {
      ERROR_message("Input has no voxels");
      RETURN(0);
   }
   if (opt->surface_only && c->nvoxels == c->size[1]) {
      ERROR_message("Input has no surfaces");
      RETURN(0);
   }
   /* A short plain file can be recognized before allocating output
      arrays. Compressed streams are checked during the actual read. */
   if (!nifti_is_gzfile(r->nim->iname)) {
      struct stat st;
      if (stat(r->nim->iname, &st) ||
          st.st_size < r->nim->iname_offset + r->nim->nvox*r->nim->nbyper) {
         ERROR_message("Incomplete CIFTI payload in %.4096s", opt->input);
         RETURN(0);
      }
   }
   /* Shared coverage and structure ID files are independent of map.
      Only dense labels and their lookup tables need a file per map. */
   int nmaps = !text_matrix && c->tables ? c->size[0] : 1;
   int padding = !opt->surface_only && c->nvoxels &&
                 c->nvoxels < c->dims[0]*c->dims[1]*c->dims[2];
   /* A plabel has four outputs: matrix, parcels, maps and label tables. */
   int64_t capacity = text_matrix ? 4 : ((int64_t)c->nmodels + 2)*(nmaps + 1LL) + 3;
   LabelMap *maps = NULL;
   int32_t *keys = NULL;
   if (capacity > INT_MAX) RETURN(0);
   files = calloc(capacity, sizeof(*files));
   dir = malloc(dir_len);
   if (!files || !dir) { free(files); free(dir); RETURN(0); }
   snprintf(dir, dir_len, "%s.tmp.XXXXXX", opt->prefix);
   if (!mkdtemp(dir)) {
      ERROR_message("%.4096s: %s", dir, strerror(errno));
      free(files);
      free(dir);
      RETURN(0);
   }
   if (text_matrix) {
      int pconn = !strcmp(c->type, "pconn");
      Kind columns = sdseries ? SCALAR_TABLE : pconn ? COLUMN_TABLE : PARCEL_TABLE;
      ok = plan_output(files+n++, opt, dir, MATRIX_DATA, NULL, NULL, 0) &&
           plan_output(files+n++, opt, dir, columns, NULL, NULL, 0);
      if (ok && pconn)
         ok = plan_output(files+n++, opt, dir, ROW_TABLE, NULL, NULL, 0);
      else if (ok && c->names)
         ok = plan_output(files+n++, opt, dir, MAP_TABLE, NULL, NULL, 0);
      else if (ok && opt->tsv && time_series(c))
         ok = plan_output(files+n++, opt, dir, TIMING_TABLE, NULL, NULL, 0);
      if (ok && c->tables)
         ok = plan_output(files+n++, opt, dir, LABEL_TSV, NULL, NULL, 0);
   } else {
      for (i = 0; ok && !opt->volume_only && i < c->nmodels; i++) {
         const CiftiModel *m = &c->models[i];
         if (!m->vertices) continue;
         if (m->count < m->vertices) padding = 1;
         ok = plan_output(files+n++, opt, dir, SURFACE_ROI, m, NULL, 0);
      }
      if (ok && !opt->surface_only && c->nvoxels) {
         ok = plan_output(files+n++, opt, dir, VOL_ROI, NULL, NULL, 0);
         if (ok && opt->labels)
            ok = plan_output(files+n++, opt, dir, STRUCTURES, NULL, NULL, 0) &&
                 plan_output(files+n++, opt, dir, TABLE, NULL, NULL, 0);
      }
      if (ok && c->tables) {
         maps = calloc(nmaps, sizeof(*maps));
         ok = maps != NULL;
      }
      for (j = 0; ok && j < nmaps; j++) {
         LabelMap *map = maps ? maps + j : NULL;
         if (map) {
            map->map = j;
            ok = plan_output(files+n++, opt, dir, LABEL_TSV, NULL, map, nmaps > 1);
         }
         for (i = 0; ok && !opt->volume_only && i < c->nmodels; i++) {
            const CiftiModel *m = &c->models[i];
            if (m->vertices)
               ok = plan_output(files+n++, opt, dir, METRIC, m, map, nmaps > 1);
         }
         if (ok && !opt->surface_only && c->nvoxels)
            ok = plan_output(files+n++, opt, dir, VOL_DATA, NULL, map, nmaps > 1);
      }
   }
   if (ok && series_suffix(c))
      ok = plan_output(files+n++, opt, dir, MAP_TABLE, NULL, NULL, 0);
   if (ok && mixed >= 0) {
      src.parcels = indices;
      ok = plan_output(files+n++, opt, dir, PARCEL_TABLE, NULL, NULL, 0);
   } else if (ok && opt->nseeds)
      ok = plan_output(files+n++, opt, dir, SEED_TABLE, NULL, NULL, 0);

   /* Cache dconn seeds to avoid rescanning the matrix. On compressed
      pdconn each new dense block would rewind the stream across parcels.
      Other mixed inputs are read on demand in dense_rows. */
   if (ok && (opt->nseeds || (mixed == 1 && nifti_is_gzfile(r->nim->iname)))) {
      int count = c->size[0], targets = c->size[1];
      if ((uint64_t)targets*count <= SIZE_MAX/sizeof(float))
         src.selected = calloc(targets, (size_t)count*sizeof(float));
      ok = src.selected != NULL;
      if (ok && opt->nseeds)
         ok = cifti_read_seeds(r, opt->seed_axis, indices, count, src.selected);
      else if (ok)
         ok = cifti_read_parcel_maps(r, indices, count, 0, targets, src.selected);
      if (!ok) ERROR_message("Failed to read selected %s maps", r->info.type);
   }
   if (ok && maps) {
      /* Validate the dense label matrix once before producing any files. */
      keys = calloc(c->size[1], (size_t)nmaps*sizeof(*keys));
      ok = keys && cifti_read_label_rows(r, 0, c->size[1], keys);
      for (j = 0; ok && j < nmaps; j++) {
         prepare_map(maps+j, c, j, keys, padding);
         /* Each surface gets the full sorted table, including unused keys.
            Warn once per map even when writing both hemispheres. */
         if (!opt->volume_only && c->nvoxels < c->size[1] &&
             maps[j].table->entries[0].key < 0)
            WARNING_message("Map %d: preserving negative label keys "
                            "in GIFTI. Readers requiring nonnegative keys may reject them.", j);
      }
   }
   for (i = 0; ok && i < n; i++) {
      Output *f = files+i;
      for (j = 0; j < i; j++)
         if (!strcmp(f->path, files[j].path)) ok = 0;
      if (!ok) {
         ERROR_message("Duplicate output path %.4096s", f->path);
         break;
      }
      if (f->kind == SEED_TABLE) ok = write_seeds(opt, indices, c->names, f->staged);
      else if (text_matrix || f->kind == PARCEL_TABLE || f->kind == MAP_TABLE)
         ok = write_matrix_file(r, f->kind, opt->tsv, f->staged, indices, c->size[0]);
      else if (f->surface)
         ok = write_surface(&src, f->surface, f->kind == SURFACE_ROI, f->map, f->staged);
      else if (f->kind == TABLE) ok = write_table(c, f->staged);
      else if (f->kind == LABEL_TSV) ok = write_labels_tsv(f->map, f->staged);
      else ok = write_volume(&src, f->kind, f->map, f->staged);
      if (!ok) ERROR_message("Failed to create %.4096s", f->path);
   }
   for (i = 0; ok && i < n; i++) {
      Output *f = files+i;
      /* A link refuses a new collision even after the preflight check. */
      if (opt->overwrite ? rename(f->staged, f->path) : link(f->staged, f->path)) {
         ERROR_message("%.4096s: %s", f->path, strerror(errno));
         ok = 0;
         if (!opt->overwrite)
            for (j = 0; j < i; j++) unlink(files[j].path);
      }
   }
   for (i = 0; i < n; i++) {
      if (ok) INFO_message("Wrote %.4096s", files[i].path);
      if (files[i].staged) unlink(files[i].staged);
      free(files[i].path);
      free(files[i].staged);
   }
   free(keys);
   free(src.selected);
   free(maps);
   rmdir(dir);
   free(dir);
   free(files);
   RETURN(ok);
}

/* Names must identify one parcel. Index selection remains available
   even if two parcels share a name. */
static int resolve_parcel(const CiftiAxis *axis, const ParcelChoice *choice, int *index)
{
   int i;
   if (!choice->name) {
      if (choice->index < 0 || choice->index >= axis->nparcels) {
         ERROR_message("Parcel index %d outside 0..%d", choice->index, axis->nparcels-1);
         return 0;
      }
      *index = choice->index;
      return 1;
   }
   *index = -1;
   for (i = 0; i < axis->nparcels; i++) {
      if (strcmp(axis->parcels[i].name, choice->name)) continue;
      if (*index >= 0) {
         ERROR_message("Ambiguous parcel '%.4096s'. Use -parcel_index.", choice->name);
         return 0;
      }
      *index = i;
   }
   if (*index >= 0) return 1;
   ERROR_message("Unknown parcel '%.4096s'. See -parcel_table.", choice->name);
   return 0;
}

/* Resolve connectivity maps before planning files. The temporary scalar
   axis borrows parcel names, owns seed labels and uses the opposite
   mapping for geometry. NULL indices select every parcel in input order. */
static int export_input(CiftiReader *r, Options *opt)
{
   ENTRY("export_input");
   CiftiInfo output = {0};
   CiftiAxis maps = {0};
   int axis = mixed_parcel_axis(&r->info);
   int dconn = !strcmp(r->info.type, "dconn");
   int i, ok, *indices = NULL;
   if (opt->nchoices && axis < 0) {
      ERROR_message("Parcel selection requires dpconn or pdconn input");
      RETURN(0);
   }
   if (opt->nseeds && !dconn) {
      ERROR_message("Seed options require dconn input");
      RETURN(0);
   }
   if (!dconn && axis < 0) {
      ok = split(r, opt, &r->info, NULL);
      RETURN(ok);
   }
   if (!r->info.can_read) {
      ERROR_message("Cannot read %s datatype %d", r->info.type, r->info.datatype);
      RETURN(0);
   }
   if (dconn && !opt->nseeds) {
      ERROR_message("dconn requires -seed_index, -seed_vertex or -seed_ijk. "
                      "Use -info to inspect the mappings.");
      RETURN(0);
   }
   if (dconn) axis = opt->seed_axis;
   maps.length = dconn ? opt->nseeds : opt->nchoices;
   if (maps.length) {
      indices = calloc(maps.length, sizeof(int));
      if (!indices) {
         ERROR_message("Cannot allocate map indices");
         RETURN(0);
      }
   } else maps.length = r->info.size[axis];
   maps.type = "SCALARS";
   maps.names = calloc(maps.length, sizeof(char *));
   ok = maps.names != NULL;
   if (!ok) ERROR_message("Cannot allocate map names");
   for (i = 0; ok && i < maps.length; i++) {
      const CiftiAxis *source = r->info.mapping[axis];
      if (dconn) {
         ok = resolve_seed(source, opt->seeds+i, indices+i, maps.names+i);
         if (!ok) ERROR_message("Cannot resolve seed %d on axis %d. "
                                 "Only included vertices and voxels are available.", i, axis);
      } else {
         if (indices) ok = resolve_parcel(source, opt->choices+i, indices+i);
         if (ok) maps.names[i] = source->parcels[indices ? indices[i] : i].name;
      }
   }
   if (ok) {
      set_mappings(&output, &maps, r->info.mapping[1-axis]);
      output.type = "dscalar";
      output.can_split = 1;
      ok = split(r, opt, &output, indices);
   }
   if (dconn && maps.names)
      for (i = 0; i < maps.length; i++) free(maps.names[i]);
   free(maps.names);
   free(indices);
   RETURN(ok);
}

static void usage(void)
{
   printf("Usage: 3dCIFTIsplit [-info] FILE [FILE ...]\n"
        "       3dCIFTIsplit [-hdr] [queries] FILE [FILE ...]\n"
        "       3dCIFTIsplit -labeltable FILE\n"
        "       3dCIFTIsplit -parcel_table FILE\n"
        "       3dCIFTIsplit -input FILE -prefix PREFIX [options]\n\n"
        "Inspect two-axis CIFTI-2 files, split dense data into surfaces and volume,\n"
        "or export parcels and named signals to 1D or TSV. Supply each\n"
        "input with -input or as a positional filename (.nii[.gz]).\n\n"
        "The XML mappings determine the file type. A conflicting known CIFTI\n"
        "intent code in the NIfTI header produces a warning on stderr.\n\n"
        "Inspection (no matrix data read or files created)\n"
        "  -info          Show axes, names or timing, structures, grid and size.\n"
        "                 This is the default when given only filenames.\n"
        "                 Connectivity summaries do not read the matrix.\n"
        "  -labeltable    Print one file's tables as TSV with zero-based map index,\n"
        "                 signed key, name and RGBA channels in [0,1].\n"
        "  -parcel_table  Show parcel indices, names and membership counts as TSV.\n"
        "                 Uses columns for pconn, the parcel axis for dpconn\n"
        "                 and pdconn. Indices and map numbers start at zero.\n"
        "\nQueries (one tab-separated row per input, in argument order)\n"
        "  -hdr           Print column names first. Also accepts -header_line.\n"
        "                 With no queries, use -iname -type -nmap -nloc -tr -nvox.\n"
        "  -iname         Input path as supplied on the command line.\n"
        "  -type          File type inferred from the two XML mappings.\n"
        "  -datum         Stored NIfTI datatype before scaling.\n"
        "  -nrow -ncol    Matrix lengths along XML axes 0 and 1, respectively.\n"
        "  -row_type      Mapping type of axis 0 (rows in exported tables).\n"
        "  -col_type      Mapping type of axis 1 (columns in exported tables).\n"
        "  -same_mapping  1 if index mappings match, 0 if different, NA if\n"
        "                 unknown. This does not test matrix symmetry.\n"
        "  -data_bytes    Uncompressed matrix bytes, excluding header and XML.\n"
        "  -nmap          Number of maps or samples (axis 0, axis 1 for pdconn).\n"
        "  -nloc          Number of locations or sdseries signals (axis 0 for pdconn).\n"
        "  -nparcel       Parcel count, using columns for pconn, or NA.\n"
        "  -parcels       Parcel names in input order separated by |, or NA.\n"
        "  -series_unit   CIFTI unit (SECOND, HERTZ, RADIAN or METER).\n"
        "  -series_start  Coordinate of the first sample in that unit.\n"
        "  -series_step   Signed interval between samples in that unit.\n"
        "                 Start and step include the CIFTI series exponent.\n"
        "                 All three fields give NA without a series axis.\n"
        "  -tr            Series step in seconds, otherwise NA.\n"
        "  -tstart        Series start in seconds, otherwise NA.\n"
        "  Dense queries use axis 1 except for pdconn, which uses axis 0.\n"
        "  -structures    Structure names separated by |, or NA.\n"
        "  -nvox          Included dense voxels, otherwise 0.\n"
        "  -nsurf         Number of dense surface models.\n"
        "  -nvert         Total included vertices across those surface models.\n"
        "  -n3            Three grid dimensions (ni, nj, nk).\n"
        "  -d3            Three positive voxel sizes in mm (di, dj, dk) from\n"
        "                 the CIFTI affine. Both grid queries give three NA\n"
        "                 values without a dense voxel model.\n"
        "  -label         Names separated by |, or NA. Gives signal names for\n"
        "                 sdseries, parcel names for dpconn and pdconn, and\n"
        "                 map names for scalar and label files. Non-time\n"
        "                 dtseries and ptseries give coordinate labels.\n"
        "  -nlabels       Entries per label table separated by |, or NA.\n"
        "  In paths and names, backslash escapes tabs, line breaks, | and itself.\n"
        "  In a multi-file table, an unreadable input keeps its row with NA\n"
        "  for all requested metadata. The command returns a nonzero status.\n\n");
   printf("Quick CIFTI primer\n"
        "  A CIFTI file stores a matrix and a description of what each row and\n"
        "  column means. Use -type to identify the contents and -datum to see\n"
        "  how the numbers are stored (e.g., FLOAT32).\n\n"
        "  Dense (d) data refer to individual surface vertices or volume voxels.\n"
        "  Each such location is called a grayordinate. A parcel (p) groups\n"
        "  vertices, voxels or both into a named region.\n\n"
        "  File suffix     What the file holds                        Export\n"
        "  .dtseries.nii   Samples at each location, e.g., BOLD       GIFTI/NIfTI\n"
        "  .dscalar.nii    Named maps such as cortical thickness      GIFTI/NIfTI\n"
        "  .dlabel.nii     Atlas keys linked to names and colors      GIFTI/NIfTI\n"
        "  .ptseries.nii   Samples per parcel, e.g., mean BOLD        1D or TSV\n"
        "  .pscalar.nii    Mean thickness or other values per parcel  1D or TSV\n"
        "  .plabel.nii     Label per parcel, e.g., network membership 1D or TSV\n"
        "  .sdseries.nii   Named signals, e.g., ICA time courses      1D or TSV\n"
        "  .pconn.nii      Connectivity between pairs of parcels      1D or TSV\n"
        "  .dconn.nii      Connectivity between pairs of locations    Seed maps\n"
        "  .dpconn.nii     Parcel rows by dense location columns      GIFTI/NIfTI\n"
        "  .pdconn.nii     Dense location rows by parcel columns      GIFTI/NIfTI\n\n"
        "  A series can sample time (SECOND), frequency (HERTZ), angle (RADIAN)\n"
        "  or distance (METER). Check -series_unit before interpreting a series.\n"
        "  For example, a dtseries can hold a power spectrum at each location.\n"
        "  A start of 0.01 Hz and step of 0.01 Hz give maps named 0.01_Hz,\n"
        "  0.02_Hz, 0.03_Hz and so on.\n\n"
        "  Each dpconn row or pdconn column gives a parcel's connectivity to\n"
        "  every dense location. With 100 parcels and 91,282 locations, either\n"
        "  layout yields 100 named scalar maps, each with 91,282 values.\n\n"
        "  For a run with 300 time points and 100 parcels, -nrow and -ncol give\n"
        "    type       nrow  ncol\n"
        "    ptseries   300   100\n"
        "    pconn      100   100\n"
        "  A ptseries column gives one parcel's signal over time. A pconn\n"
        "  column gives its connectivity to the parcels on the other axis.\n\n");
   printf("Conversion (one input)\n"
        "  -prefix P      Output prefix. Writes only components present.\n"
        "  -overwrite     Replace existing regular outputs. Required even if\n"
        "                 AFNI_DECONFLICT is set to OVERWRITE.\n\n"
        "  Diagnostics and AFNI traces go to stderr unless AFNI_TRACE_FILE\n"
        "  redirects tracing. Set AFNI_DONT_LOGFILE=YES to disable command\n"
        "  logging to ~/.afni.log.\n\n"
        "  Conversion skips CIFTI Matrix and NamedMap MetaData, including\n"
        "  provenance and per-map display palettes. Keep the original CIFTI\n"
        "  for these details. Map names and label tables are separate from\n"
        "  MetaData and are exported as described below.\n\n"
        "Non-time series (.dtseries, .ptseries and .sdseries)\n"
        "  Each sample becomes a scalar map labeled by its coordinate in Hz,\n"
        "  rad or m. Map i uses start + i * step, starting at i = 0. Descending\n"
        "  series keep their order. No TR or time offset is assigned.\n"
        "  Dense maps use NIfTI sub-brick labels and GIFTI array names. In 1D,\n"
        "  RowLabels identify the maps. Parcel or signal columns stay intact.\n"
        "  All formats write P.maps.tsv with zero-based row (map index), label,\n"
        "  numeric value, original unit and step. Use it for full precision.\n\n"
        "Text matrices (.ptseries, .pscalar, .plabel, .pconn and .sdseries)\n"
        "  P.1D stores one column per parcel or named signal, in input order.\n"
        "  ColumnLabels gives the names. P.parcels.tsv matches -parcel_table\n"
        "  for ptseries, pscalar and plabel.\n"
        "  Each sdseries column is a signal without a spatial mapping.\n"
        "  P.scalars.tsv gives the zero-based column and original signal name.\n"
        "  Each ptseries or sdseries row is a sample. For time series, RowTR\n"
        "  and CIFTISeriesStart give the positive step and start in seconds.\n"
        "  Each pscalar or plabel row is a map. RowLabels and P.maps.tsv give\n"
        "  the names. A plabel matrix stores exact integer keys. P.labels.tsv\n"
        "  matches -labeltable, including unused keys and RGBA values. Use both\n"
        "  the map number and key to look up a label.\n"
        "  A pconn keeps its full rectangular matrix and both parcel orders.\n"
        "  P.rows.tsv and P.columns.tsv describe axes 0 and 1 independently.\n"
        "  P.1D also has RowLabels. Values are never symmetrized.\n"
        "  -tsv           Write P.tsv with column names in the first row.\n"
        "                 For time series, P.timing.tsv records start and TR\n"
        "                 in seconds. Other series use P.maps.tsv.\n"
        "  Matrix headers percent-encode semicolons, quotes, percent signs,\n"
        "  controls and ambiguous spaces. Sidecars retain the original names.\n"
        "  The matrix is held in memory as int32 keys or double precision values.\n"
        "  No parcel expansion is performed.\n\n");
   printf("Parcel and dense connectivity (.dpconn.nii and .pdconn.nii)\n"
        "  By default, export all parcels in input order as dense scalar maps.\n"
        "  -parcel_name NAME  Select an exact, case-sensitive parcel name.\n"
        "  -parcel_index N    Select by zero-based index, including when names\n"
        "                     are ambiguous. Use -parcel_table to find indices.\n"
        "  Repeat and combine selectors to set map order. Repeats are kept.\n"
        "  P.parcels.tsv lists output map number, original parcel index, name,\n"
        "  vertex and voxel counts. Geometry and masks use the dense axis.\n"
        "  No parcel averaging or expansion is performed. Compressed pdconn\n"
        "  input buffers the selected maps in memory as float32 values.\n\n");
   printf("Dense connectivity (.dconn.nii, seed extraction only)\n"
        "  -seed_axis A   Choose seed axis 1 (default) or 0 for all seeds.\n"
        "                 Axis 1 reads contiguous vectors. Axis 0 scans the\n"
        "                 matrix in blocks. Compressed input may require\n"
        "                 decompressing earlier data even for axis 1.\n"
        "  -seed_index N  Matrix index on the seed axis.\n"
        "  -seed_vertex STRUCTURE V  Full mesh vertex, e.g. CORTEX_LEFT 123.\n"
        "  -seed_ijk I J K  Voxel in the seed axis's original grid.\n"
        "  All indices are zero based. Repeat seed options in desired map order.\n"
        "  Only included locations are valid. Each seed yields a scalar map on\n"
        "  the opposite axis. Axis 1 selects matrix[:,N], axis 0 matrix[N,:].\n"
        "  P.seeds.tsv records map labels, indices and coordinates. Memory for\n"
        "  selected values scales with seed count times target length.\n\n"
        "Dense outputs (including parcel and seed maps)\n"
        "  -surface_only  Write surface files only.\n"
        "  -volume_only   Write volume files only.\n"
        "  -vol_labels    Also write P.vol.structures.nii.gz and a matching\n"
        "                 .tsv table of voxel structure IDs (0 = background).\n"
        "\n  P.L.func.gii, P.R.func.gii or P.STRUCTURE.func.gii contain one\n"
        "  array per map or sample on the full vertex list. Supply matching\n"
        "  meshes separately for display. P.vol.nii.gz contains only the\n"
        "  original voxel data. No cortical projection or resampling is done.\n"
        "  Missing scalar and series values are zero. P.L.roi.shape.gii and\n"
        "  P.vol.roi.nii.gz mark included locations, even measured zeros.\n"
        "  Multiple scalars use an AFNI bucket (x,y,z,1,maps). A tilde in a\n"
        "  volume label becomes an underscore for AFNI compatibility.\n"
        "  Time series require a positive step in seconds. Timing uses NIfTI\n"
        "  toffset and TR, and GIFTI TimeStart and TimeStep metadata.\n"
        "  Real float32/64 and 8/16/32-bit integer inputs are scaled once.\n"
        "  Scalar and series outputs use float32 and retain NaN and Inf.\n\n"
        "Dense labels (.dlabel.nii)\n"
        "  Each map has a separate table. A single map produces P.L.label.gii,\n"
        "  P.R.label.gii (or other structures), P.vol.nii.gz and P.labels.tsv.\n"
        "  Multiple maps use P.map000, P.map001, ... in place of P. Coverage\n"
        "  masks and optional -vol_labels structure IDs are shared.\n"
        "  Keys must be exact int32 values in the corresponding table. All\n"
        "  entries are kept, including unused ones. GIFTI requires nonnegative\n"
        "  keys. Surface export warns once per map with negative keys and\n"
        "  preserves the original values and table. Padding uses the ??? key,\n"
        "  then a unique transparent key. If neither is available, a new\n"
        "  transparent key is added only when padding is needed.\n"
        "  GIFTI stores names and RGBA with up to six significant digits per\n"
        "  color channel. The TSV and NIfTI Caret extension retain full RGBA\n"
        "  precision. AFNI's VALUE_LABEL_DTABLE stores names only. AFNI may\n"
        "  use a different palette or round large keys when reading floats.\n\n");
   printf("Not yet implemented\n"
        "\n"
        "  Three-axis CIFTI-2 files\n"
        "    These store a stack of parcel connectivity matrices. Both inspection\n"
        "    and export currently require exactly two CIFTI axes.\n"
        "    .pconnscalar.nii   One matrix per named measure or condition.\n"
        "    .pconnseries.nii   One matrix per regular sample, such as a time\n"
        "                       point or frequency bin.\n\n"
        "  Specialized Workbench formats\n"
        "    .dconn.wbsparse    Sparse connections between dense locations.\n"
        "    .fiberTEMP.nii     Estimated fiber orientations.\n"
        "    .trajTEMP.wbsparse Sparse fiber trajectory data.\n"
        "    .trajMaps.wbsparse Maps of fiber trajectories.\n\n"
        "  Legacy and reserved formats\n"
        "    CIFTI-1            Earlier format for dense and parcel data.\n"
        "    .dtraj.nii         Reserved for dense trajectories. CIFTI-2 does\n"
        "                       not define a data layout for this suffix.\n\n"
        "  Export limits for supported files\n"
        "    .dconn.nii         No full dense connectivity matrix export.\n"
        "                       Select seeds to extract individual maps.\n"
        "    .ptseries.nii, .pscalar.nii, .plabel.nii and .pconn.nii\n"
        "                       No expansion of parcel values onto member\n"
        "                       vertices or voxels. Use the 1D or TSV output.\n"
        "    .dtseries.nii, .ptseries.nii and .sdseries.nii\n"
        "                       Descending time axes and unrecognized series\n"
        "                       units allow inspection only. Descending Hz,\n"
        "                       rad and m axes are supported.\n\n");
   printf("Examples:\n"
        "  The filenames below assume both cortical surfaces and a volume.\n"
        "  Only structures present in the input are written. Inspection commands\n"
        "  print to the terminal without creating files.\n\n"
        "  1. Split a dense CIFTI time series into NIfTI and GIFTI files.\n"
        "     3dCIFTIsplit -input rest.dtseries.nii -prefix split\n\n"
        "     Writes  split.vol.nii.gz     split.L.func.gii       split.R.func.gii\n"
        "             split.vol.roi.nii.gz split.L.roi.shape.gii  split.R.roi.shape.gii\n\n"
        "  2. Include a volume of structure IDs and a table of their names.\n"
        "     3dCIFTIsplit -input rest.dtseries.nii -prefix rest -vol_labels\n\n"
        "     Writes  rest.vol.nii.gz     rest.L.func.gii       rest.R.func.gii\n"
        "             rest.vol.roi.nii.gz rest.L.roi.shape.gii  rest.R.roi.shape.gii\n"
        "             rest.vol.structures.nii.gz  rest.vol.structures.tsv\n\n"
        "  3. Export only the surface maps and coverage masks from a dense scalar.\n"
        "     3dCIFTIsplit -surface_only -prefix stats stats.dscalar.nii\n\n"
        "     Writes  stats.L.func.gii       stats.R.func.gii\n"
        "             stats.L.roi.shape.gii  stats.R.roi.shape.gii\n\n"
        "  4. Inspect the contents of a CIFTI file before splitting it.\n"
        "     3dCIFTIsplit rest.dtseries.nii\n\n"
        "     Prints the axes, timing, structures, volume grid and data size.\n\n"
        "  5. Compare dense files using the default query table.\n"
        "     3dCIFTIsplit -hdr *.d*.nii\n\n"
        "     Prints one row per file under iname, type, nmap, nloc, tr and nvox.\n\n"
        "  6. Compare surface and volume coverage, grid dimensions and voxel sizes.\n"
        "     3dCIFTIsplit -hdr -iname -nvert -nvox -n3 -d3 run*.dtseries.nii\n\n"
        "     Prints iname, nvert, nvox, ni, nj, nk, di, dj and dk for each run.\n\n"
        "  7. Get four values without a header for use in a script.\n"
        "     3dCIFTIsplit -type -nmap -tr -nvox rest.dtseries.nii\n\n"
        "     Prints file type, time point count, TR in seconds and voxel count.\n\n"
        "  8. Look up atlas labels and their colors.\n"
        "     3dCIFTIsplit -labeltable atlas.dlabel.nii\n\n"
        "     Prints map number, label key, name and RGBA values as a TSV table.\n\n"
        "  9. Split a single-map atlas and preserve its label table and colors.\n"
        "     3dCIFTIsplit -prefix atlas atlas.dlabel.nii\n\n"
        "     Writes  atlas.vol.nii.gz     atlas.L.label.gii      atlas.R.label.gii\n"
        "             atlas.vol.roi.nii.gz atlas.L.roi.shape.gii  atlas.R.roi.shape.gii\n"
        "             atlas.labels.tsv\n\n");
   printf(" 10. Compare the number of samples, parcel count and TR across runs.\n"
        "     3dCIFTIsplit -hdr -iname -nmap -nparcel -tr *.ptseries.nii\n\n"
        "     Prints one row per file under iname, nmap, nparcel and tr.\n\n"
        " 11. Identify the parcel in each time series column.\n"
        "     3dCIFTIsplit -parcel_table rest.ptseries.nii\n\n"
        "     Prints column index, parcel name, vertex count and voxel count.\n\n"
        " 12. Export parcel time series with one column per parcel.\n"
        "     3dCIFTIsplit -prefix signals rest.ptseries.nii\n\n"
        "     Writes  signals.1D  signals.parcels.tsv\n\n"
        " 13. Export parcel scalar values as a tab-separated matrix.\n"
        "     3dCIFTIsplit -tsv -prefix measures stats.pscalar.nii\n\n"
        "     Writes  measures.tsv  measures.parcels.tsv  measures.maps.tsv\n\n"
        " 14. Compare the dimensions of a time series and a connectivity matrix.\n"
        "     3dCIFTIsplit -hdr -type -nrow -ncol rest.ptseries.nii rest.pconn.nii\n\n"
        "     Prints the file type, row count and column count for each input.\n\n"
        " 15. Check whether each network uses the same parcels on both axes.\n"
        "     3dCIFTIsplit -hdr -iname -nrow -ncol -same_mapping -data_bytes \\\n"
        "         *.pconn.nii\n\n"
        "     Prints file name, dimensions, mapping agreement and matrix byte count.\n\n"
        " 16. Export a parcel connectivity matrix with row and column labels.\n"
        "     3dCIFTIsplit -prefix network rest.pconn.nii\n\n"
        "     Writes  network.1D  network.rows.tsv  network.columns.tsv\n\n"
        " 17. Find parcel names and zero-based indices for selecting maps.\n"
        "     3dCIFTIsplit -parcel_table rest.dpconn.nii\n\n"
        "     Prints map number, parcel index, name, vertex count and voxel count.\n\n"
        " 18. Export one dense connectivity map for every parcel.\n"
        "     3dCIFTIsplit -prefix all rest.dpconn.nii\n\n"
        "     Writes  all.vol.nii.gz     all.L.func.gii       all.R.func.gii\n"
        "             all.vol.roi.nii.gz all.L.roi.shape.gii  all.R.roi.shape.gii\n"
        "             all.parcels.tsv\n\n"
        " 19. Export two parcel maps in the requested order, by name then index.\n"
        "     3dCIFTIsplit -prefix pick -parcel_name 'Left V1' \\\n"
        "         -parcel_index 12 rest.pdconn.nii\n\n"
        "     Writes  pick.vol.nii.gz     pick.L.func.gii       pick.R.func.gii\n"
        "             pick.vol.roi.nii.gz pick.L.roi.shape.gii  pick.R.roi.shape.gii\n"
        "             pick.parcels.tsv\n\n"
        " 20. Extract a dense connectivity map for one seed by matrix index.\n"
        "     3dCIFTIsplit -prefix seed -seed_index 12345 rest.dconn.nii\n\n"
        "     Writes  seed.vol.nii.gz     seed.L.func.gii       seed.R.func.gii\n"
        "             seed.vol.roi.nii.gz seed.L.roi.shape.gii  seed.R.roi.shape.gii\n"
        "             seed.seeds.tsv\n\n"
        " 21. Extract seed maps for a left cortical vertex and a volume voxel.\n"
        "     3dCIFTIsplit -prefix maps -seed_vertex CORTEX_LEFT 123 \\\n"
        "         -seed_ijk 45 54 36 rest.dconn.nii\n\n"
        "     Writes  maps.vol.nii.gz     maps.L.func.gii       maps.R.func.gii\n"
        "             maps.vol.roi.nii.gz maps.L.roi.shape.gii  maps.R.roi.shape.gii\n"
        "             maps.seeds.tsv\n\n");
   printf(" 22. Export parcel labels with a color table for each map.\n"
        "     3dCIFTIsplit -prefix nets atlas.plabel.nii\n\n"
        "     Writes  nets.1D  nets.parcels.tsv  nets.maps.tsv  nets.labels.tsv\n\n"
        " 23. Export named time courses as columns in an AFNI 1D file.\n"
        "     3dCIFTIsplit -prefix components run.sdseries.nii\n\n"
        "     Writes  components.1D  components.scalars.tsv\n\n"
        " 24. Export the same time courses as TSV with a separate timing table.\n"
        "     3dCIFTIsplit -tsv -prefix ica run.sdseries.nii\n\n"
        "     Writes  ica.tsv  ica.scalars.tsv  ica.timing.tsv\n\n"
        " 25. Compare the sampling axes of a time course and a power spectrum.\n"
        "     3dCIFTIsplit -hdr -iname -series_unit -series_start -series_step \\\n"
        "         rest.dtseries.nii power.dtseries.nii\n\n"
        "     Prints each filename, unit, first coordinate and signed step.\n\n"
        " 26. Split a HERTZ series into one dense scalar map per frequency.\n"
        "     3dCIFTIsplit -prefix freq power.dtseries.nii\n\n"
        "     Writes  freq.vol.nii.gz     freq.L.func.gii       freq.R.func.gii\n"
        "             freq.vol.roi.nii.gz freq.L.roi.shape.gii  freq.R.roi.shape.gii\n"
        "             freq.maps.tsv\n\n"
        " 27. Export parcel spectra with a frequency label on each row.\n"
        "     3dCIFTIsplit -prefix spectra power.ptseries.nii\n\n"
        "     Writes  spectra.1D  spectra.parcels.tsv  spectra.maps.tsv\n\n"
        " 28. Export named signals sampled at angles in radians as TSV.\n"
        "     3dCIFTIsplit -tsv -prefix phase angle.sdseries.nii\n\n"
        "     Writes  phase.tsv  phase.scalars.tsv  phase.maps.tsv\n");
   PRINT_COMPILE_DATE;
}

/* Consume one seed selector. Resolve it only after the global axis and
   the complete input mapping are known. */
static int parse_seed(Seed *seed, int argc, char **argv, int *pos)
{
   const char *flag = argv[*pos];
   int i, n = 1;
   if (!strcmp(flag, "-seed_vertex")) {
      seed->kind = SEED_VERTEX;
      if (++*pos >= argc) return 0;
      seed->structure = argv[*pos];
      if (!strncmp(seed->structure, "CIFTI_STRUCTURE_", 16)) seed->structure += 16;
      if (!*seed->structure || *seed->structure == '-') return 0;
   } else if (!strcmp(flag, "-seed_ijk")) {
      seed->kind = SEED_IJK;
      n = 3;
   } else seed->kind = SEED_INDEX;
   for (i = 0; i < n; i++) {
      const char *s;
      if (++*pos >= argc) return 0;
      s = argv[*pos];
      if (!parse_integer(&s, seed->coord+i) || *s || seed->coord[i] < 0) return 0;
   }
   return 1;
}

/* Parse all arguments before opening any file, especially for conversion.
   The caller provides argc slots per argument array. */
static int run(int argc, char **argv, const char **inputs, Query *fields,
               Seed *seeds, ParcelChoice *choices)
{
   ENTRY("run");
   Options opt = {0};
   int i, j, n = 0, ninputs = 0, ok = 1;
   int info = 0, labeltable = 0, parcels = 0, header = 0;
   const Query *columns = fields;
   /* mainENTRY consumes -overwrite and sets this flag. An environment
      setting of AFNI_DECONFLICT alone must not permit replacement. */
   opt.overwrite = THD_get_quiet_overwrite();
   opt.seeds = seeds;
   opt.choices = choices;
   opt.seed_axis = -1;
   for (i = 1; i < argc; i++) {
      const char *s = argv[i];
      if (!strcmp(s, "-h") || !strcmp(s, "-help")) { usage(); RETURN(1); }
      if (!strcmp(s, "-info")) info = 1;
      else if (!strcmp(s, "-hdr") || !strcmp(s, "-header_line")) header = 1;
      else if (!strcmp(s, "-labeltable")) labeltable = 1;
      else if (!strcmp(s, "-parcel_table")) parcels = 1;
      else if (!strcmp(s, "-tsv")) opt.tsv = 1;
      else if (!strcmp(s, "-vol_labels")) opt.labels = 1;
      else if (!strcmp(s, "-surface_only")) opt.surface_only = 1;
      else if (!strcmp(s, "-volume_only")) opt.volume_only = 1;
      else if (!strcmp(s, "-parcel_name") || !strcmp(s, "-parcel_index")) {
         ParcelChoice *choice = choices + opt.nchoices++;
         const char *value = ++i < argc ? argv[i] : "";
         if (!strcmp(s, "-parcel_name")) {
            if (!*value) {
               ERROR_message("Supply a name for -parcel_name");
               RETURN(0);
            }
            choice->name = value;
         } else if (!parse_integer(&value, &choice->index) || *value || choice->index < 0) {
            ERROR_message("Invalid or missing argument for %s", s);
            RETURN(0);
         }
      } else if (!strcmp(s, "-seed_axis")) {
         if (opt.seed_axis >= 0 || ++i == argc || (strcmp(argv[i], "0") && strcmp(argv[i], "1"))) {
            ERROR_message("Supply -seed_axis once with 0 or 1");
            RETURN(0);
         }
         opt.seed_axis = argv[i][0]-'0';
      } else if (!strcmp(s, "-seed_index") || !strcmp(s, "-seed_vertex") ||
                 !strcmp(s, "-seed_ijk")) {
         if (!parse_seed(seeds+opt.nseeds, argc, argv, &i)) {
            ERROR_message("Invalid or missing arguments for %s. See -help.", s);
            RETURN(0);
         }
         opt.nseeds++;
      }
      else if (!strcmp(s, "-input") || !strcmp(s, "-prefix")) {
         int prefix = !strcmp(s, "-prefix");
         if ((prefix && opt.prefix) || ++i == argc || argv[i][0] == '-' || !*argv[i]) {
            ERROR_message("Supply one value for %s", s);
            RETURN(0);
         }
         if (prefix) opt.prefix = argv[i];
         else inputs[ninputs++] = argv[i];
      } else if (*s && *s != '-') inputs[ninputs++] = s;
      else {
         for (j = 0; j < NQUERY && strcmp(s, queries[j]); j++) {}
         if (j == NQUERY) {
            ERROR_message("Unexpected argument '%.4096s'. See -help.", s);
            RETURN(0);
         }
         fields[n++] = (Query)j;
      }
   }

   if ((opt.seed_axis >= 0 && !opt.nseeds) || (opt.nseeds && !opt.prefix)) {
      ERROR_message("Seed extraction requires -prefix and at least one seed");
      RETURN(0);
   }
   if (opt.nchoices && (!opt.prefix || opt.nseeds)) {
      ERROR_message("Parcel selection requires -prefix and cannot be combined with seeds");
      RETURN(0);
   }
   if (opt.seed_axis < 0) opt.seed_axis = 1;
   if (!ninputs || info + labeltable + parcels + (header || n) + (opt.prefix != NULL) > 1 ||
       (opt.surface_only && (opt.volume_only || opt.labels)) ||
       (!opt.prefix && (opt.tsv || opt.overwrite || opt.labels || opt.volume_only || opt.surface_only))) {
      ERROR_message("Supply input and choose -info, -labeltable, -parcel_table, queries or -prefix. See -help.");
      RETURN(0);
   }
   if ((opt.prefix || labeltable || parcels) && ninputs != 1) {
      ERROR_message("%s requires exactly one input",
                    opt.prefix ? "-prefix" : parcels ? "-parcel_table" : "-labeltable");
      RETURN(0);
   }
   if (opt.prefix) PRINT_VERSION("3dCIFTIsplit");
   if (header && !n) {
      columns = default_fields;
      n = sizeof(default_fields)/sizeof(default_fields[0]);
   }
   if (header) show_row(columns, n, NULL, NULL);

   /* Keep one reader open at a time. A failed input must not shift
      subsequent query rows when scripts omit the filename column. */
   for (i = 0; i < ninputs; i++) {
      CiftiReader *r = cifti_open(inputs[i]);
      if (!r) {
         if (n && ninputs > 1) show_row(columns, n, inputs[i], NULL);
         ok = 0;
         continue;
      }
      if (opt.prefix) {
         opt.input = inputs[i];
         ok = export_input(r, &opt);
      } else if (labeltable) ok = write_label_tables(stdout, &r->info);
      else if (parcels) ok = parcel_table(stdout, &r->info, 1, NULL, 0);
      else if (n) show_row(columns, n, inputs[i], &r->info);
      else {
         if (ninputs > 1) printf("%sFile: %s\n", i ? "\n" : "", inputs[i]);
         show_info(&r->info);
      }
      cifti_close(r);
   }
   RETURN(ok && !ferror(stdout));
}

int main(int argc, char **argv)
{
   const char **inputs;
   Query *fields;
   Seed *seeds;
   ParcelChoice *choices;
   int ok;
#ifdef USE_TRACING
   /* mainENTRY falls back to stdout on open failure. Select the stream
      here and consume the setting so it won't reopen the file. */
   const char *trace_file = getenv("AFNI_TRACE_FILE");
   if (trace_file) {
      DBG_fp = fopen(trace_file, "w");
      unsetenv("AFNI_TRACE_FILE");
   }
   if (!DBG_fp) DBG_fp = stderr;
#endif
   mainENTRY("3dCIFTIsplit main");
   machdep();
   if (argc == 1 && !THD_get_quiet_overwrite()) { usage(); RETURN(0); }
   AFNI_logger("3dCIFTIsplit", argc, argv);
   inputs = calloc(argc, sizeof(*inputs));
   fields = calloc(argc, sizeof(*fields));
   seeds = calloc(argc, sizeof(*seeds));
   choices = calloc(argc, sizeof(*choices));
   ok = inputs && fields && seeds && choices;
   if (ok) ok = run(argc, argv, inputs, fields, seeds, choices);
   else ERROR_message("Cannot allocate command arguments");
   free(fields);
   free(seeds);
   free(choices);
   free(inputs);
   RETURN(ok ? 0 : 1);
}
#endif /* CIFTI_READER_ONLY */
