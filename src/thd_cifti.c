/* CIFTI-2 dense, parcel and connectivity data. See the CIFTI-2 specification at
   https://www.nitrc.org/projects/cifti/ (MatrixIndicesMap and BrainModel).
   The first matrix dimension is NIfTI dim[5], not a spatial dimension. */
#include "thd_cifti.h"
#include <sys/stat.h>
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

/* One handle owns the stream, the NIfTI header and the parsed XML
   mappings. Opening reads metadata. Sample reads seek on demand. */
struct CiftiReader {
   CiftiInfo info;
   nifti_image *nim;
   znzFile fp;
};

const CiftiInfo *cifti_info(const CiftiReader *r)
{
   return &r->info;
}

int cifti_is_compressed(const CiftiReader *r)
{
   return nifti_is_gzfile(r->nim->iname);
}

int cifti_check_payload(const CiftiReader *r)
{
   struct stat st;
   if (cifti_is_compressed(r)) return 1;
   return !stat(r->nim->iname, &st) &&
          st.st_size >= r->nim->iname_offset + r->info.data_bytes;
}

void cifti_clear_table(CiftiLabelTable *table)
{
   int i;
   for (i = 0; i < table->count; i++) free(table->entries[i].name);
   free(table->entries);
   *table = (CiftiLabelTable){0};
}

/* Free one mapping, including partially parsed membership lists. */
void cifti_free_axis(CiftiAxis *c)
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
      for (i = 0; i < c->length; i++) cifti_clear_table(c->tables+i);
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
   if (r->info.mapping[1] != r->info.mapping[0]) cifti_free_axis(r->info.mapping[1]);
   cifti_free_axis(r->info.mapping[0]);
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

/* ---------------------- XML mapping parser ---------------------- */
typedef enum {
   ROOT, MATRIX, AXIS, MODEL, VOLUME, NAMED, LABEL_TABLE, SURFACE, PARCEL,
   MAP_NAME, LABEL_ENTRY, INDICES, PARCEL_INDICES, TRANSFORM, IGNORE
} Element;

/* One parse_extension() call owns the Expat parser and text buffer.
   xml_start records the path and attaches allocations to the destination.
   xml_text joins fragments of the current leaf (even numbers can span
   callbacks). xml_end interprets the leaf and finalizes each whole axis.
   Caret labels use the same callbacks with a temporary axis and no info. */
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

const CiftiLabel *cifti_find_label(const CiftiLabelTable *table, double value)
{
   CiftiLabel label = {0};
   if (!table || !table->count || !isfinite(value) || value < INT32_MIN ||
       value > INT32_MAX || trunc(value) != value) return NULL;
   label.key = (int32_t)value;
   return bsearch(&label, table->entries, table->count, sizeof(label), by_key);
}

/* A duplicate key would silently change the meaning of every sample
   assigned to it. Sort once for binary search during payload reads. */
int cifti_sort_table(CiftiLabelTable *table)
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

/* Parse the three comma-separated grid sizes once. Their product must
   fit the int indices used for flat voxel offsets throughout the reader. */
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

/* Track only elements we use. A skipped subtree has its own nesting
   count so arbitrary metadata never changes the active mapping. */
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

/* Append a fragment of a leaf. The text-bearing Element values start
   at MAP_NAME. Whitespace between parent elements has no meaning. */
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

static int finalize_parsed_parcels(CiftiAxis *c);
static int finalize_parsed_models(CiftiAxis *c);

/* A leaf now has all its text. At the closing MatrixIndicesMap we
   also have the declarations needed to interpret its member lists. */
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
         else if (c->parcels && !finalize_parsed_parcels(c))
            parse_error(p, "invalid parcel count, surface or membership");
         else if (!strcmp(c->type, "BRAIN_MODELS") && !finalize_parsed_models(c))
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
         if (!cifti_sort_table(c->tables + p->nmaps))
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

/* Run once at the end of a PARCELS mapping. Resolve each part's mesh
   size and replace 3*count voxel coordinates with count flat indices.
   Only actual members need scratch space. The XML length bounds their
   number. On failure discard the partially converted mapping. */
static int finalize_parsed_parcels(CiftiAxis *c)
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

/* Run once at the end of a parsed BRAIN_MODELS mapping. Sort models
   by offset so their intervals tile the dense axis without gaps. Keep
   each model's index order. A voxel list enters as 3*count IJK values
   and leaves as count flat indices. Fresh axes already contain flat
   indices and must skip this step. Discard the mapping on failure. */
static int finalize_parsed_models(CiftiAxis *c)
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
   /* Accumulate voxels across structures in scratch[0..n). Each mesh
      has its own vertex numbering, so reuse the tail for each surface. */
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
static void set_mappings(CiftiInfo *c, CiftiAxis *axis0, CiftiAxis *axis1)
{
   c->mapping[0] = axis0;
   c->mapping[1] = axis1;
   c->axis[0] = axis0->type;
   c->axis[1] = axis1->type;
   c->size[0] = axis0->length;
   c->size[1] = axis1->length;
   c->names = axis0->names;
   c->tables = axis0->tables;
   c->start = axis0->start;
   c->step = axis0->step;
   c->unit = axis0->unit;
   c->nmodels = axis1->nmodels;
   c->models = axis1->models;
   c->nvoxels = axis1->nvoxels;
   c->nparcels = axis1->nparcels;
   c->parcels = axis1->parcels;
   memcpy(c->dims, axis1->dims, sizeof(c->dims));
   memcpy(c->affine, axis1->affine, sizeof(c->affine));
}

void cifti_scalar_view(CiftiInfo *view, CiftiAxis *maps, CiftiAxis *locations)
{
   *view = (CiftiInfo){0};
   set_mappings(view, maps, locations);
   view->type = "dscalar";
   view->can_split = 1;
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
int cifti_same_mapping(const CiftiAxis *a, const CiftiAxis *b)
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

/* Classify by the ordered pair of mappings. This also determines which
   axis contains the parcels when a filename or intent is misleading. */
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

static const struct { int code; const char *type; } intents[] = {
   {3001,"dconn"}, {3002,"dtseries"}, {3003,"pconn"}, {3004,"ptseries"},
   {3005,"dtraj"}, {3006,"dscalar"}, {3007,"dlabel"}, {3008,"pscalar"},
   {3009,"pdconn"}, {3010,"dpconn"}, {3011,"pconnseries"}, {3012,"pconnscalar"},
   {0,NULL}
};

/* CIFTI-2 Appendix A assigns intents to specific axis combinations.
   Trust the validated XML for all reads. An unspecified intent or a
   code we do not recognize makes no checkable claim about the axes. */
static void warn_intent(const char *path, int code, const CiftiInfo *c)
{
   int i;
   const char *declared = NULL;
   for (i = 0; intents[i].type; i++)
      if (code == intents[i].code) declared = intents[i].type;
   if (!declared) return;
   if (strcmp(declared, c->type))
      WARNING_message("%.4096s: NIfTI intent %d (%s) conflicts with "
                      "CIFTI XML. Using XML mappings %.128s x %.128s (%s).\n",
                      path, code, declared, c->axis[0], c->axis[1], c->type);
}

/* XML axis holding the parcel maps, or -1 for other matrix types. */
int cifti_mixed_parcel_axis(const CiftiInfo *c)
{
   if (!strcmp(c->type, "dpconn")) return 0;
   if (!strcmp(c->type, "pdconn")) return 1;
   return -1;
}

/* Coordinate labels for non-temporal CIFTI-2 series. Unknown units are
   inspectable, but never imply seconds or an unlabeled scalar export. */
const char *cifti_series_suffix(const CiftiInfo *c)
{
   if (!c->unit) return NULL;
   if (!strcmp(c->unit, "HERTZ"))  return "Hz";
   if (!strcmp(c->unit, "RADIAN")) return "rad";
   if (!strcmp(c->unit, "METER"))  return "m";
   return NULL;
}

int cifti_time_series(const CiftiInfo *c)
{
   return c->unit && !strcmp(c->unit, "SECOND");
}

/* The XML exponent has already been applied to start and step. */
double cifti_series_coordinate(const CiftiInfo *c, int index)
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

/* A Workbench label volume wraps the same LabelTable syntax inside
   CaretExtension / VolumeInformation. Only accept a single map at index
   zero. Ignore unrelated metadata and reuse the CIFTI label validator. */
static void XMLCALL caret_start(void *user, const char *name, const char **attrs)
{
   Parse *p = user;
   if (p->skipped) { p->skipped++; return; }
   if (!p->depth && !strcmp(name, "CaretExtension")) p->stack[p->depth++] = ROOT;
   else if (p->depth == 1 && !strcmp(name, "VolumeInformation")) {
      if (p->matrix_seen || strcmp(attr(attrs,"Index"), "0")) {
         parse_error(p, "expected one volume at index 0");
         return;
      }
      p->matrix_seen = 1;
      p->stack[p->depth++] = MATRIX;
   } else if (p->depth == 2 && !strcmp(name, "LabelTable") && !p->c->tables->count)
      p->stack[p->depth++] = LABEL_TABLE;
   else if (p->depth >= 3) xml_start(user, name, attrs);
   else p->skipped = 1;
}

/* Parse a padded XML extension with shared text, validation and cleanup. */
static int parse_extension(Parse *p, const char *xml, int len, XML_StartElementHandler start)
{
   int ok;
   if (len < 1 || !xml) return 0;
   while (len && !xml[len-1]) len--;
   p->xml_length = len;
   p->parser = XML_ParserCreate(NULL);
   if (!p->parser) return 0;
   XML_SetUserData(p->parser, p);
   XML_SetElementHandler(p->parser, start, xml_end);
   XML_SetCharacterDataHandler(p->parser, xml_text);
   XML_SetStartDoctypeDeclHandler(p->parser, reject_doctype);
   ok = XML_Parse(p->parser, xml, len, XML_TRUE) == XML_STATUS_OK;
   if (!ok)
      ERROR_message("%s XML line %lu: %s\n", start == xml_start ? "CIFTI" : "Caret",
                    (unsigned long)XML_GetCurrentLineNumber(p->parser),
                    p->error ? p->error : XML_ErrorString(XML_GetErrorCode(p->parser)));
   XML_ParserFree(p->parser);
   free(p->text);
   return ok;
}

int cifti_read_caret_table(const char *xml, int len, CiftiLabelTable *table)
{
   CiftiAxis axis = {.tables=table};
   Parse p = {.c=&axis};
   return table && !table->count && parse_extension(&p, xml, len, caret_start) && table->count;
}

/* Finish the metadata view before reading any samples. A readable
   numeric payload can still lack a supported whole-file export. */
static int read_mapping(CiftiInfo *c, const nifti1_extension *ext)
{
   ENTRY("read_mapping");
   Parse p = {.info=c};
   int ok = parse_extension(&p, ext->edata, ext->esize-8, xml_start);
   if (!ok || !c->mapping[0] || !c->mapping[1]) RETURN(0);
   set_mappings(c, c->mapping[0], c->mapping[1]);
   c->same_mapping = cifti_same_mapping(c->mapping[0], c->mapping[1]);
   c->type = matrix_type(c);
   c->can_split = cifti_mixed_parcel_axis(c) >= 0 ||
                  !strcmp(c->type, "dscalar") || !strcmp(c->type, "dlabel") ||
                  !strcmp(c->type, "pscalar") || !strcmp(c->type, "pconn") ||
                  !strcmp(c->type, "plabel") ||
                  ((!strcmp(c->type, "dtseries") || !strcmp(c->type, "ptseries") ||
                    !strcmp(c->type, "sdseries")) &&
                   ((cifti_time_series(c) && c->step > 0) ||
                    (cifti_series_suffix(c) && isfinite(cifti_series_coordinate(c, c->size[0]-1)))));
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

/* first and count address individual samples in file order. Exactly
   one destination receives the scaled samples. For labels, the axis-0
   index (sample offset modulo dim[5]) selects the correct key table.
   Bypass nifti_read_buffer's replacement of nonfinite samples with zero.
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
            if (!cifti_find_label(table, scaled)) {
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
static int read_axis0_vectors(CiftiReader *r, int first, int count, float *out,
                              int32_t *keys, double *values)
{
   if (!r || first < 0 || count < 1 || count > r->info.size[1] - first) return 0;
   return read_samples(r, first*r->nim->nu, count*r->nim->nu, out, keys, values);
}

int cifti_read_rows(CiftiReader *r, int first, int count, float *out)
{
   return read_axis0_vectors(r, first, count, out, NULL, NULL);
}

int cifti_read_double_rows(CiftiReader *r, int first, int count, double *out)
{
   return read_axis0_vectors(r, first, count, NULL, NULL, out);
}

int cifti_read_label_rows(CiftiReader *r, int first, int count, int32_t *out)
{
   return read_axis0_vectors(r, first, count, NULL, out, NULL);
}

/* Gather dense targets for selected parcels or dconn seeds. With maps
   on axis 1, each map is contiguous on disk. With maps on axis 0, each
   target's maps are contiguous. Both paths produce out[target*count+map]. */
static int read_maps(CiftiReader *r, int map_axis, const int *indices, int count,
                     int first, int targets, float *out)
{
   int i, j, width = r->info.size[0], ok = 1;
   if (!r->info.can_read || !out || count < 1 || first < 0 || targets < 1 ||
       targets > r->info.size[1-map_axis] - first ||
       (uint64_t)targets * count > SIZE_MAX / sizeof(float)) return 0;
   if (indices) {
      for (i = 0; i < count; i++)
         if (indices[i] < 0 || indices[i] >= r->info.size[map_axis]) return 0;
   } else if (count != r->info.size[map_axis]) return 0;
   if (map_axis == 1) {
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
      /* Narrow only selected values. Other maps may contain finite
         doubles outside the range of a float32 output. */
      double *block;
      int start, block_locations = 524288 / width; /* 4 MiB, or at least one vector */
      if (block_locations < 1) block_locations = 1;
      if (block_locations > targets) block_locations = targets;
      block = calloc((size_t)block_locations*width, sizeof(double));
      if (!block) return 0;
      for (start = 0; ok && start < targets; ) {
         int n = targets-start < block_locations ? targets-start : block_locations;
         ok = read_axis0_vectors(r, first+start, n, NULL, NULL, block);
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
   int axis = r ? cifti_mixed_parcel_axis(&r->info) : -1;
   if (axis < 0) return 0;
   return read_maps(r, axis, indices, count, first, nloc, out);
}

#ifndef CIFTI_READER_ONLY
/* Serialize the reader's validated membership lists in matrix order.
   Surface indices are full mesh IDs. Voxel indices invert flatten_voxels()
   on the original grid, without sorting or reorienting the volume. */
static void write_brain_models(FILE *fp, const CiftiAxis *axis)
{
   int i, j, nx = axis->dims[0], ny = axis->dims[1];
   if (nx) {
      fprintf(fp, "<Volume VolumeDimensions=\"%d,%d,%d\">\n"
              "<TransformationMatrixVoxelIndicesIJKtoXYZ MeterExponent=\"-3\">\n",
              nx, ny, axis->dims[2]);
      for (i = 0; i < 4; i++)
         for (j = 0; j < 4; j++)
            fprintf(fp, "%.17g%c", axis->affine[i][j], j == 3 ? '\n' : ' ');
      fputs("</TransformationMatrixVoxelIndicesIJKtoXYZ>\n</Volume>\n", fp);
   }
   for (i = 0; i < axis->nmodels; i++) {
      const CiftiModel *m = axis->models+i;
      fprintf(fp, "<BrainModel IndexOffset=\"%d\" IndexCount=\"%d\" "
              "BrainStructure=\"CIFTI_STRUCTURE_%s\" ", m->offset, m->count, m->structure);
      if (m->vertices) {
         fprintf(fp, "ModelType=\"CIFTI_MODEL_TYPE_SURFACE\" "
                 "SurfaceNumberOfVertices=\"%d\">\n<VertexIndices>", m->vertices);
         for (j = 0; j < m->count; j++)
            fprintf(fp, "%s%d", j ? " " : "", m->index[j]);
         fputs("</VertexIndices>\n", fp);
      } else {
         fputs("ModelType=\"CIFTI_MODEL_TYPE_VOXELS\">\n<VoxelIndicesIJK>\n", fp);
         for (j = 0; j < m->count; j++) {
            int k = m->index[j];
            fprintf(fp, "%d %d %d\n", k%nx, k/nx%ny, k/nx/ny);
         }
         fputs("</VoxelIndicesIJK>\n", fp);
      }
      fputs("</BrainModel>\n", fp);
   }
}

/* Preserve XML text across newline and attribute whitespace normalization. */
static void write_xml_text(FILE *fp, const char *s)
{
   for (; *s; s++) {
      switch (*s) {
         case '&': fputs("&amp;", fp); break;
         case '<': fputs("&lt;", fp); break;
         case '>': fputs("&gt;", fp); break;
         case '"': fputs("&quot;", fp); break;
         case '\r': fputs("&#13;", fp); break;
         case '\n': fputs("&#10;", fp); break;
         case '\t': fputs("&#9;", fp); break;
         default: fputc(*s, fp);
      }
   }
}

/* Retain each label map's complete, independent key space. */
static void write_named_maps(FILE *fp, const CiftiAxis *a)
{
   int i, j;
   for (i = 0; i < a->length; i++) {
      fputs("<NamedMap><MapName>", fp);
      write_xml_text(fp, a->names[i]);
      fputs("</MapName>", fp);
      if (a->tables) {
         fputs("<LabelTable>", fp);
         for (j = 0; j < a->tables[i].count; j++) {
            CiftiLabel *e = a->tables[i].entries+j;
            fprintf(fp, "<Label Key=\"%d\" Red=\"%.17g\" Green=\"%.17g\" "
                    "Blue=\"%.17g\" Alpha=\"%.17g\">", e->key,
                    e->rgba[0], e->rgba[1], e->rgba[2], e->rgba[3]);
            write_xml_text(fp, e->name);
            fputs("</Label>", fp);
         }
         fputs("</LabelTable>", fp);
      }
      fputs("</NamedMap>\n", fp);
   }
}

/* Preserve parcel order and membership, including multi-structure parcels. */
static void write_parcels(FILE *fp, const CiftiAxis *a)
{
   int i, j, k, nx = a->dims[0], ny = a->dims[1];
   for (i = 0; i < a->nsurfaces; i++)
      fprintf(fp, "<Surface BrainStructure=\"CIFTI_STRUCTURE_%s\" "
              "SurfaceNumberOfVertices=\"%d\"/>\n", a->surfaces[i].name, a->surfaces[i].vertices);
   for (i = 0; i < a->nparcels; i++) {
      CiftiParcel *parcel = a->parcels+i;
      fputs("<Parcel Name=\"", fp);
      write_xml_text(fp, parcel->name);
      fputs("\">\n", fp);
      for (j = 0; j < parcel->nparts; j++) {
         CiftiParcelPart *p = parcel->parts+j;
         if (p->structure) {
            fprintf(fp, "<Vertices BrainStructure=\"CIFTI_STRUCTURE_%s\">", p->structure);
            for (k = 0; k < p->count; k++) fprintf(fp, " %d", p->index[k]);
            fputs("</Vertices>\n", fp);
         } else {
            fputs("<VoxelIndicesIJK>", fp);
            for (k = 0; k < p->count; k++) {
               int v = p->index[k];
               fprintf(fp, " %d %d %d", v%nx, v/nx%ny, v/nx/ny);
            }
            fputs("</VoxelIndicesIJK>\n", fp);
         }
      }
      fputs("</Parcel>\n", fp);
   }
}

/* Write a CIFTI-2 mapping with physical coordinates already in base units. */
static void write_axis(FILE *fp, const CiftiAxis *a, int dim)
{
   fprintf(fp, "<MatrixIndicesMap AppliesToMatrixDimension=\"%d\" "
           "IndicesMapToDataType=\"CIFTI_INDEX_TYPE_%s\"", dim, a->type);
   if (a->unit) {
      fprintf(fp, " NumberOfSeriesPoints=\"%d\" SeriesExponent=\"0\" "
              "SeriesStart=\"%.17g\" SeriesStep=\"%.17g\" SeriesUnit=\"",
              a->length, a->start, a->step);
      write_xml_text(fp, a->unit);
      fputs("\"/>\n", fp);
      return;
   }
   fputs(">\n", fp);
   if (a->names) write_named_maps(fp, a);
   else {
      write_brain_models(fp, a);
      if (a->parcels) write_parcels(fp, a);
   }
   fputs("</MatrixIndicesMap>\n", fp);
}

/* Validate UTF-8 and XML characters before attaching the extension. */
static int add_matrix_xml(nifti_image *nim, const CiftiAxis *axis0, const CiftiAxis *axis1)
{
   int ok;
   size_t len = 0;
   char *xml = NULL;
   FILE *fp = open_memstream(&xml, &len);
   XML_Parser parser;
   if (!fp) return 0;
   fputs("<CIFTI Version=\"2\"><Matrix>\n", fp);
   write_axis(fp, axis0, 0);
   write_axis(fp, axis1, 1);
   fputs("</Matrix></CIFTI>\n", fp);
   ok = !ferror(fp);
   if (fclose(fp) || len > INT_MAX - 32) ok = 0;
   parser = XML_ParserCreate(NULL);
   if (!parser) ok = 0;
   if (ok && XML_Parse(parser, xml, (int)len, XML_TRUE) != XML_STATUS_OK) {
      ERROR_message("Invalid output CIFTI XML at line %lu: %s",
                    (unsigned long)XML_GetCurrentLineNumber(parser),
                    XML_ErrorString(XML_GetErrorCode(parser)));
      ok = 0;
   }
   if (parser) XML_ParserFree(parser);
   if (ok) ok = !nifti_add_extension(nim, xml, (int)len+1, NIFTI_ECODE_CIFTI);
   free(xml);
   return ok;
}

/* Gather in map-major order, then transpose in tiles when CIFTI wants
   the map index first. A large run needs one scratch copy on disk, not
   a resident matrix in addition to the currently loaded hemisphere. */
enum { TILE_BYTES = 16*1024*1024 };

int cifti_matrix_init(CiftiMatrix *m, int maps, int locations, int datatype)
{
   int width = datatype == DT_FLOAT64 ? 8 : 4;
   uint64_t count;
   if (maps < 1 || locations < 1 ||
       (datatype != DT_FLOAT32 && datatype != DT_FLOAT64 && datatype != DT_INT32)) return 0;
   count = (uint64_t)maps*locations;
   if (count > INT64_MAX/width || (uint64_t)maps > SIZE_MAX/width ||
       (uint64_t)locations > SIZE_MAX/width) return 0;
   m->maps = maps;
   m->locations = locations;
   m->datatype = datatype;
   m->width = width;
   if (count <= TILE_BYTES/width) m->data = calloc(count, width);
   else m->scratch = tmpfile();
   return m->data != NULL || m->scratch != NULL;
}

void cifti_matrix_clear(CiftiMatrix *m)
{
   if (m->scratch) fclose(m->scratch);
   free(m->data);
   *m = (CiftiMatrix){0};
}

int cifti_matrix_put(CiftiMatrix *m, int map, int first, int count, const void *values)
{
   int64_t offset;
   if (!values || map < 0 || map >= m->maps || first < 0 || count < 1 ||
       first > m->locations-count) return 0;
   offset = ((int64_t)map*m->locations + first)*m->width;
   if (m->scratch)
      return !fseeko(m->scratch, offset, SEEK_SET) &&
             fwrite(values, m->width, count, m->scratch) == count;
   memcpy(m->data+offset, values, (size_t)count*m->width);
   return 1;
}

/* Axis 0 must vary fastest on disk. When gathering pdconn components,
   locations already vary fastest and we can stream the scratch matrix.
   Otherwise transpose one tile at a time. In the header's dscalar example
   the two slices A0 A1 A2 and B0 B1 B2 become A0 B0 A1 B1 A2 B2. */
static int write_payload(znzFile fp, const CiftiMatrix *m, int locations_first)
{
   size_t width = m->width, stride = (size_t)m->maps*width;
   size_t block = TILE_BYTES/stride;
   size_t start, i, j;
   unsigned char *tile, *slice;
   int ok;
   if (m->scratch && fflush(m->scratch)) return 0;
   if (locations_first) {
      int64_t left = (int64_t)m->maps*m->locations;
      if (m->data) return znzwrite(m->data, width, left, fp) == left;
      if (fseeko(m->scratch, 0, SEEK_SET)) return 0;
      slice = malloc(TILE_BYTES);
      if (!slice) return 0;
      while (left > 0) {
         size_t n = MIN(left, TILE_BYTES/width);
         if (fread(slice, width, n, m->scratch) != n || znzwrite(slice, width, n, fp) != n)
            break;
         left -= n;
      }
      free(slice);
      return left == 0;
   }
   if (!block) block = 1;
   if (block > m->locations) block = m->locations;
   tile = malloc(block*stride);
   slice = malloc(block*width);
   ok = slice && tile;
   for (start = 0; ok && start < m->locations; start += block) {
      size_t n = MIN(block, m->locations-start);
      for (i = 0; ok && i < m->maps; i++) {
         int64_t offset = ((int64_t)i*m->locations + start)*width;
         const unsigned char *src = slice;
         if (m->scratch) {
            if (fseeko(m->scratch, offset, SEEK_SET) || fread(slice, width, n, m->scratch) != n) {
               ok = 0;
               break;
            }
         } else src = m->data+offset;
         for (j = 0; j < n; j++)
            memcpy(tile+j*stride+i*width, src+j*width, width);
      }
      if (ok) ok = znzwrite(tile, width, n*m->maps, fp) == n*m->maps;
   }
   free(slice);
   free(tile);
   return ok;
}

int cifti_write_matrix(const char *path, const CiftiAxis *axis0, const CiftiAxis *axis1,
                       const CiftiMatrix *matrix, int locations_first)
{
   ENTRY("cifti_write_matrix");
   int64_t dims[8] = {6, 1, 1, 1, 1, 0, 0, 1};
   CiftiInfo info = {0};
   int i, ok;
   nifti_image *nim;
   znzFile fp = NULL;
   if (!axis0 || !axis1 || !matrix || (!matrix->data && !matrix->scratch) ||
       matrix->maps != (locations_first ? axis1 : axis0)->length ||
       matrix->locations != (locations_first ? axis0 : axis1)->length ||
       !!axis0->tables != (matrix->datatype == DT_INT32)) {
      ERROR_message("CIFTI matrix shape or datatype disagrees with its axes");
      RETURN(0);
   }
   info.axis[0] = axis0->type;
   info.axis[1] = axis1->type;
   info.type = matrix_type(&info);
   if (!strcmp(info.type, "other")) {
      ERROR_message("Unsupported pair of CIFTI mappings");
      RETURN(0);
   }
   dims[5] = axis0->length;
   dims[6] = axis1->length;
   nim = nifti_make_new_nim(dims, matrix->datatype, 0);
   if (!nim) {
      ERROR_message("Cannot allocate CIFTI output header");
      RETURN(0);
   }
   nim->nifti_type = NIFTI_FTYPE_NIFTI2_1;
   nim->intent_code = 3000;
   for (i = 0; intents[i].type; i++)
      if (!strcmp(info.type, intents[i].type)) nim->intent_code = intents[i].code;
   if (nim->intent_code == 3006) strcpy(nim->intent_name, "ConnDenseScalar");
   /* Dry runs stop at the same validated in-memory extension. */
   ok = add_matrix_xml(nim, axis0, axis1);
   if (!ok) ERROR_message("Cannot build CIFTI XML extension");
   if (ok && path) {
      if (!nifti_set_filenames(nim, path, 0, 1))
         fp = nifti_image_write_hdr_img(nim, 2, "wb");
      ok = fp && write_payload(fp, matrix, locations_first);
      if (fp && znzclose(fp)) ok = 0;
   }
   nifti_image_free(nim);
   RETURN(ok);
}
#endif
