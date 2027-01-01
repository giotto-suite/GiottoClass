# GiottoClass 0.8.30

## breaking changes
- The verb generics (`processData()`, `filterData()`, `reduceData()`, `clusterData()`, `analyzeData()`, `createNetwork()`) and the param family classes come from the new GiottoGenerics package, and GiottoClass no longer exports them: call them as `GiottoGenerics::reduceData()`, or attach GiottoGenerics. GiottoClass's own methods of them are no longer exported, since exporting a method also exports its generic; dispatch is unchanged. Reinstall Giotto, GiottoDisk and GiottoConnect after upgrading: their installed methods are not found until they are rebuilt.

# GiottoClass 0.8.29

## new
- `as.list()` on a `giottoMulti` lists its samples, each as a `gmultiSample` that records its position, then its joint subobjects; `setGiotto()` puts such a list back, samples first and in place. `setGiotto(mg, g, sample = "a")` adds or replaces a sample under the same guards as `mg[["a"]] <- g`.

## changes
- Replacing a multi's samples keeps its frozen subset when every sample's IDs stay as they were; any other change is still refused while the multi holds a subset or joint results.
- `[[` and `as.list()` are documented as returning what an object stores; data is read through the getters (adr/0022).

# GiottoClass 0.8.28

## changes
- `remapIDs(rename =)` is much faster on many IDs, which also speeds up writing a sample's spatial network through a `giottoMulti`.

# GiottoClass 0.8.27

## changes
- Networks are written to disk without a `type`, which the GiottoDisk store no longer keeps (GiottoDisk 0.0.0.31). The network object still says what kind it is.

# GiottoClass 0.8.26

## changes
- On an object with a disk source, a network is written into the source from its edge table when it is set, without being converted to an `igraph` and back. Without a source it is kept as an `igraph`, as before.
- Network params (`kNNNetworkParam()` and the others) take `output = "data.table"` (default), `"igraph"` or `"parquet"`; `"auto"` is gone. `createNetwork()` on a matrix no longer takes `backend`: `output = "parquet"` writes a store to the artifact dump.
- `createNetwork()` keeping a spatial network in each sample of a `giottoMulti` builds it in the sample's own cell IDs instead of adding and removing the `sample::` prefix, which is over twice as fast at 200k cells per sample.

## bug fixes
- A spatial network built over a `giottoMulti`'s shared frame is written into the multi's disk source, as its other networks are. It stayed in memory.
- A radius or Delaunay network over a reduction can be kept on an object with a disk source. Setting it errored.

# GiottoClass 0.8.25

## changes
- `saveGiotto()` saves with `qs2` when the qs2 package is installed (`method = "auto"`, the default), several times faster to write and read than RDS, and as RDS otherwise, both to a folder and to a disk source. `qs2` saves and loads use `determine_cores()` threads (set with `options(giotto.cores =)`) unless `nthreads` is given.

# GiottoClass 0.8.24

## changes
- A `giottoMulti` with a disk source writes its nearest-neighbour and spatial networks to that source when they are set, as a `giotto` does, instead of keeping them in memory and in its snapshot file.

## bug fixes
- The kNN `createNearestNetwork()` keeps beside a named sNN takes the sNN's name, with `sNN` changed to `kNN` (`sNN.pca_pc15` keeps `kNN.pca_pc15`). It was always `kNN.<reduction>`, so a second sNN over the same reduction replaced the first one's kNN.

# GiottoClass 0.8.23

## changes
- A new `giottoMulti` starts its own line of snapshots: its first save no longer lists its samples' snapshots as parents. `joinGiottoObjects()` still does, since a joined object is made from theirs.

# GiottoClass 0.8.22

## changes
- A `giottoMulti`'s assembled feature metadata keeps only the columns every sample has and agrees on, such as annotations. A sample's own results, such as its `hvf` column, are left out instead of taken from the first sample; compute them on the multi.

# GiottoClass 0.8.21

## bug fixes
- `objHistory()` works on a `giottoMulti`, returning the steps recorded on the multi itself. It failed at dispatch.

# GiottoClass 0.8.20

## bug fixes
- A `giottoMulti` no longer lists joint expression that no sample holds, such as a `nucleus` matrix when the samples have expression only for `cell`. `filterGiotto()` and `subsetGiotto()` across every spatial unit read those entries and failed.
- A disk-backed multi's joint expression can be normalized: an expression object accepts a union of on-disk expression stores as well as a single one.

# GiottoClass 0.8.19

## changes
- `gmultiMapping(mg, which, handle)` returns one handle's entry, `NA` skips included, as the setter of the same form replaces it. An undeclared handle is an error naming the declared ones and how to declare it, instead of `NULL`.

# GiottoClass 0.8.18

## new
- `spatValues()` reads a polygon's geometry as the value `"geom"`, as WKB, in the frame of `space` when one is given (`svkey("geom", poly_info = "cell")`).
- `spatValues(output =)` returns a disk-backed object's values as a lazy `"duckdb"`, `"arrow"` or `"sedona"` query, through the object's `valuesCarrier()`, which GiottoDisk provides. An object held in memory always returns a `data.table`.

## changes
- A list of svkeys may span spatial units that share cell IDs, such as cells and nuclei: at least half of the smaller unit's IDs must match, or the call errors. Each unit's keys are full-joined as before, and the units are joined by `unit_join` (`"full"`, `"inner"`, or a unit whose cells are the rows). A `view` resolves on one unit and narrows the others.
- `spatValues()` reports an error raised while reading values from a slot that holds them, such as a missing file or a view that cannot resolve, instead of "not found".

# GiottoClass 0.8.17

## new
- `remapIDs(mg, rename =)` on a `giottoMulti` renames IDs in a sample's child and in the multi's own results together, keeping the multi's subset: one sample's cells with `sample =` (IDs as the sample's own or `sample::id`), or a feature type's features in every sample.

## bug fixes
- `featIDs(mg, feat_type =)` returns that feature type's features; it returned the default feature type's whatever was asked. A child whose features are renamed is picked up by the multi like one whose cells are.

# GiottoClass 0.8.16

## changes
- Resolving a view on a `giottoMulti` takes each sample's share of the surviving cells from the multi's cell map, once for every sample, instead of scanning the whole set by prefix for each one: 0.8 s instead of 4.1 s at 10M cells over 16 samples.
- Reads through a multi take cached `sample::id` IDs for a sample's cells in any order or subset, such as a narrowed or reordered disk-backed store, when there are enough of them for a lookup to beat pasting the namespace on (about 5% of the sample): 5 to 6 times faster at 2.5M cells.

# GiottoClass 0.8.15

## bug fixes
- `mg[i]` and `samples =` on a multi's getters narrow joint disk-backed networks to the kept samples' cells; they used to return every sample's.

## changes
- Narrowing a subobject to a set of cell or feature IDs (subsets, views, `samples =`) matches character IDs through data.table's `%chin%`, about three times faster than `%in%` at 10M cells.

# GiottoClass 0.8.14

## breaking changes
- `spatIDs()` and `featIDs()` on a `giottoMulti` select samples with `samples =`, as the multi's getters do, in place of `object =`.

# GiottoClass 0.8.13

## changes
- `names(mg) <-` renames the sample namespace in every joint subobject through `remapIDs()`, disk-backed ones included, and keeps the multi's subset.
- A network read through a multi and written back with `sample =` is stored in the sample's own IDs, disk-backed ones included. One that carries another sample's IDs, such as a network merged across samples, is refused.
- `remapIDs(rename =)` can change an ID's namespace (`a::c1` to `b::c1`). It still cannot add or nest one.

# GiottoClass 0.8.12

## changes
- A `giottoMulti` keeps each spatial unit's `sample::id` cell IDs, built once, so reads through the multi reuse them instead of namespacing every cell again, and `spatIDs(mg, spat_unit =)` no longer rebuilds them on each call. They follow a renamed child ID and a `gmultiMapping()` edit.
- `spatIDs()` on a `giottoMulti` with no `spat_unit` returns the multi's default spatial unit, the one its reads use, instead of each child's own default.

# GiottoClass 0.8.11

## breaking changes
- `remapCellIDs(prefix =)` becomes `remapIDs()`: `namespace =` sets a sample namespace on a subobject's cell IDs, and `rename = c(old = "new")` renames cell or feature IDs (`ids =`), on a giotto object across every subobject of the spatial unit or feature type in one step, disk-backed polygons and points included (their stores rename as they are read).
- `createGiottoMulti()` and adding a child to a multi refuse a child whose cell IDs carry a namespace (`sample::id`): the multi gives each sample its own.
- `gobject$x <- value` follows `addCellMetadata()`: values named by cell ID are matched by ID (cells without one get `NA`); unnamed values must be one per row in `pDataDT()` order or a single value, and a wrong length is an error. `gobject$cell_ID <- value` is refused. The column is written to a copy of the metadata, so another object sharing the table is not changed.

# GiottoClass 0.8.10

## breaking changes
- On a `giottoMulti`, `getSpatialLocations()`, `getPolygonInfo()`,
  `getFeatureInfo()` and `getGiottoImage()` return one object instead of a
  list per sample. Name the sample with `samples =` or `"sample::name"`, or
  pass `per_sample = TRUE` for the list. Asking for several is otherwise an
  error unless a `combinedSpace` is given, which folds its members'
  locations, polygons or points into one object. Samples holding no such
  content are skipped instead of failing the read.
- `getSpatialNetwork()` on a `giottoMulti` returns one network: several
  samples' networks are merged, with no edges between samples, and `output =`
  is honoured. `per_sample = TRUE` returns each sample's own. Disk-backed
  networks merge without being read into memory when their class combines
  with `rbind2()`.
- `combineMetadata()` and `combineCellData()` on a `giottoMulti` read through
  the multi's getters, so cell IDs are `sample::cell_ID` and the subset and
  mapping apply. Like the spatial getters they return one sample's table, or a
  `combinedSpace`'s members in one table, and take `samples =` and
  `per_sample = TRUE`.
- On a `giottoMulti`, `spatValues()` name params take the `"sample::name"`
  shorthand, as do the names in an `svkey()`, and it reads polygon
  attributes across samples as it reads spatial locations.
- `getMultiomics()` on a `giottoMulti` takes `samples =` and the
  `"sample::name"` shorthand, narrowing a result along its cell-named
  dimensions; `setMultiomics()` refuses `::` in a result name.
- `getNearestNetwork()` and `getSpatialNetwork()` take `view =`.
- `createNetwork()` with a kNN or sNN param, spatial smoothing
  (`processData()` with `spatialSmoothParam()`) and label proportions
  (`analyzeData()` with `labelProportionsParam()`, and
  `calculateLabelProportions()`) run on a `giottoMulti`. A network over
  spatial locations on a multi is refused with a pointer to
  `createSpatialNetwork()`. Label proportions take `key =` naming where the
  labels are read from.
- `addSpatialCentroidLocations()` on a `giottoMulti` writes each sample's
  centroids as that sample's spatial locations.
- `createNetwork()` on a `giotto` or `giottoMulti` writes the network into the
  object by default; `output =` returns it instead, as a network object,
  `igraph` or `data.table`. Its `space =` is now a coordinate frame for spatial
  input, and on a `giottoMulti` it builds spatial networks per sample or
  across a `combinedSpace` itself, over the cells the multi's subset keeps. `key = "spatial_locs"` or
  `"dimension_reduction"` picks the input.
- `createSpatialNetwork()`, `createSpatialKNNnetwork()`,
  `createSpatialDelaunayNetwork()` and `createNearestNetwork()` take `output =`
  and deprecate `return_gobject`. On a `giottoMulti`, a returned per-sample
  spatial network is the samples' networks merged.
- Reading several samples' spatial networks as an edge table
  (`getSpatialNetwork(mg, output = "networkDT")`) stacks the samples' tables
  instead of building a merged graph, which is several times faster on large
  networks. A merged network no longer carries the first sample's `misc`.
- `setSpatialNetwork()` on a `giottoMulti` takes `sample =` to write a
  sample's own network.
- `recordGiottoStep()` called with only the object records the running call,
  finding the calling function itself, so object-level methods and wrappers
  record their steps without counting stack frames. Each operation records
  one step, named for the function the user called; the spatial and nearest
  network wrappers had recorded `update_giotto_params` instead.
  `update_giotto_params()` is deprecated and records through it, and the
  `toplevel_params` argument of `subsetGiotto()`, `subsetGiottoLocs()` and
  `createSpatialFeaturesKNNnetwork()` is deprecated.
- The setters refuse an argument they do not take, naming it, instead of
  silently ignoring it. On a `giottoMulti` that includes `sample =` and
  `samples =` on the joint setters, which write for every sample.

# GiottoClass 0.8.9

## new
- The virtual Param family classes move here from Giotto, with no methods, so
  any package can add an engine to them: `spatAutoCorParam` (spatially
  variable features), `markersParam` (marker features) and `cccParam`
  (cell-cell communication). Giotto's engines extend them as before.
- New virtual `spatialDomainParam` family for spatial domain methods
  (`clusterData()` engines that use the spatial network, such as HMRF), with
  `$` accessors. Unlike `bluster::BlusterParam`, which clusters the rows of a
  matrix, its engines read the spatial context.

# GiottoClass 0.8.8

## new
- Nearest-neighbour networks can carry neighbourhood-scaled weights as extra
  columns next to the distance `weight`: `include_connectivity = TRUE` adds
  UMAP's fuzzy-graph `connectivity`, and `include_jaccard = TRUE` adds the
  neighbour-set overlap `jaccard`. `sNNNetworkParam(method = "jaccard")`
  links every pair whose neighbour sets overlap, pruned below `prune`.
  Cluster on one by naming it as the clustering weight column.
  `createNearestNetwork()` takes the same options (`snn_method`,
  `snn_prune`).

# GiottoClass 0.8.7

## new
- `objManifest()` takes `slots =`, `detail =` and `output = "data.table"`.
  `detail = "keys"` reads keys and classes only, at the cost of listing a
  slot; `"contents"` adds cached cell and feature IDs, column names and
  dimensions; `"full"` is the fingerprinted manifest as before. The table
  output has one row per subobject, and records can be filtered by their
  keys, such as `spat_unit =`.
- `objManifest()` works on a `giottoMulti`. Its records describe what the
  multi's getters return: joint content stored on the multi, joint expression
  and metadata assembled through the mapping, and each sample's spatial
  content.
- `getGiotto()` fetches one subobject by its keys from whichever slot holds
  it, through that slot's getter. Several matches in one slot are left to the
  getter's default; matches in several slots are an error naming the key that
  tells them apart, such as `slot =` for a `raw` that is both an expression
  matrix and spatial locations.
- `gkey()` makes a subobject key to pass as `getGiotto(key = )`. A key is
  identity only: views, spaces and samples are settings of the read. Its
  string form, `@slot/feat_type/name/method`, is the GiottoLens item key
  without the item.

## changes
- `createNetwork()` on a `giotto` and `processData()` with
  `spatialSmoothParam()` take `key =` naming their input, the same key
  `getGiotto()` takes, defaulting to what they read before. The smoothing's
  network is `network =`. Their name params, such as `dim_reduction_name`,
  refine the key. `createNetwork()`'s `space` is deprecated, so `space` always
  means a coordinate frame.
- `svkey` extends `gkey`, so both are built from the same params and found
  by the same lookup: `spatValues()` reads from the subobjects
  `getGiotto()` would match. `gkey()` and `getGiotto()` take `spatValues()`'s
  name params, such as `expression_values =`, which imply their slot. A
  `gkey` may leave its slot out, to be searched for in every slot.
- `getGiotto(key = )` takes a list of keys and returns a list of subobjects,
  one per key, as `spatValues()` reads a list of `svkey`s.
- Manifest records are keyed by where their subobject sits, which is what a
  getter fetches by. A record whose subobject's own tags disagree is flagged.
- The 25 `list_*()` functions are deprecated in favour of
  `objManifest(output = "data.table")`, one table of every slot's subobjects
  and their keys. They read it now, so on a `giottoMulti` they report what its
  getters return, and `list_spatial_networks()` lists its joint and
  per-sample networks instead of refusing.
- `manifestDiff()` compares fingerprints only between two full manifests.
- `spatValues(svkey = )` treats a key as a template the call refines: params
  given beside it take precedence over the key's own, where before they were
  ignored. `view`, `space` and `samples` now apply to a single key as they do
  to a list.
- `spatValues()` skips a slot whose names cannot hold the requested values
  without fetching it, so a search on a `giottoMulti` no longer assembles its
  joint expression to look for a metadata column.
- `spatValues()` and `getGiotto()` resolve a view once per call for all the
  values or keys they read, instead of once per key.
- `spatValues(svkey = list(...))` reads keys that point at the same
  subobject in one read, instead of once per key.
- A printed manifest lists records whose tags disagree with their position
  under "tags disagree" rather than "unreadable". `objManifest(output =
  "data.table")` no longer checks tags, which it could not report.

## fixes
- `spatValues(space = )` returns spatial locations in that space; it returned
  them untransformed. Values that are not coordinates are unchanged.
- `spatValues()` reads, of the subobjects in a slot, the one holding the most
  of the requested values, and the default on a tie. It read only the
  default, so values in a non-default enrichment or matrix were not found.
- `spatValues()` reads several spatial units again, from `spat_unit = c(...)`
  or an `svkey`; it errored with "unused arguments".
- `spatValues(poly_info = )` reads the polygon set it names; it read the
  default spatial unit's instead. On a `giottoMulti`, `samples =` now narrows
  spatial locations, enrichments and reductions too.

# GiottoClass 0.8.6

## breaking changes
- On a `giottoMulti`, `@mapping` is the only way sample content becomes joint
  content. Asking for a spatial unit, feature type or matrix the mapping does
  not declare is an error, instead of quietly reading whichever samples happen
  to carry that name. Joint content stored on the multi is still read by any
  name.
- `on_missing` is removed from `getExpression()`, `getCellMetadata()` and
  `getFeatureMetadata()` on a `giottoMulti`. A mapped sample that cannot
  produce the item is always an error, and the mapping says how panels and
  columns join.
- `::` is reserved in names on a `giottoMulti`: its setters, mapping handles
  and group names refuse a name containing it, since `"a::raw"` reads as
  sample `a`, name `raw`.
- `getSpatialNetwork()` on a `giottoMulti` reads a network stored on the
  multi only by name; with no name it reads each sample's own. `samples =`
  narrows a stored network to those samples' cells, rather than reading the
  samples' own networks in its place.

## new
- `gmultiMapping()` records a join per feature type, `"inner"` by default:
  `gmultiMapping(mg, "join", "rna") <- "outer"` keeps every sample's
  features, with a 0 where a sample did not measure one and a logical
  `measured_<sample>` column per sample in the joint feature metadata.
- Building a `giottoMulti` and editing its mapping report feature panels that
  differ across samples, and warn when under half the features are shared.
- `setSpatialLocations()`, `setPolygonInfo()`, `setFeatureInfo()` and
  `setGiottoImage()` on a `giottoMulti` take `sample =`, writing into that
  sample, also after joint results or a subset exist. IDs read through the
  multi can be written back as they are. A write may add content, including a
  new spatial unit or feature type, which joins the mapping, but not change
  an existing spatial unit's cells.
- `getDimReduction()`, `getNearestNetwork()` and `getSpatialEnrichment()` on a
  `giottoMulti` take `samples =`, narrowing the joint result to those samples'
  cells.
- `"sample::name"` works on every `giottoMulti` getter with a `name` or
  `values` argument, as shorthand for `samples = "sample", name = "name"`. The
  prefix may be a group, and several prefixed entries must share one name.

## changes
- Joint cell metadata on a `giottoMulti` takes the union of the samples'
  columns, `NA` where a sample lacks one.
- `gmultiMapping<-` says directly when an entry is not character.
- The per-sample spatial getters on a `giottoMulti`, and
  `createSpatialNetwork()` building in each sample, use only the samples the
  mapping keys to the requested spatial unit or feature type, under each
  sample's own name for it.

# GiottoClass 0.8.4

## changes
- `getPolygonInfo()` on a `giottoMulti` returns `sample::poly_ID` IDs, in the
  geometry, the polygons' own ID cache and centroids, and their overlaps, like
  everything else read through the multi. Only the part a call returns is
  rewritten. An in-memory polygon set is copied to do so; a disk-backed one
  applies the prefix as it is read. A sample's own polygons keep their local
  IDs: `getPolygonInfo(mg[["a"]])`.

## bug fixes
- `loadGiotto()` loads a saved `giottoMulti` from its project again; it
  failed on the image step, which now runs for each sample, reconnecting its
  images.

# GiottoClass 0.8.3

## bug fixes
- `resolveRecipe()` on a `giottoMulti` evaluates the view once, on the multi,
  and narrows each sample to its share, as the multi's getters do. A view
  filtering on a joint-only metadata column no longer fails, and the multi's
  subset now reaches the samples, also with no view given.

## changes
- `resolveKeep()` takes `bound =` (cells the set is limited to, such as a
  multi's subset) and `from =` / `sample =` (one sample's share of a multi's
  set, in that sample's own IDs, without evaluating the view again).
  Coordinators in other packages should honour them.

## bug fixes
- `getPolygonInfo()` on a `giottoMulti` narrows disk-backed polygons to the
  multi's subset and view. Before, it failed when asked for the
  `giottoPolygon`, and returned every polygon otherwise.

# GiottoClass 0.8.2

## changes
- On a `giottoMulti`, per-sample spatial networks from `getSpatialNetwork()`
  have `sample::cell_ID` vertex names, like everything else read through the
  multi. A sample's own network keeps its local IDs:
  `getSpatialNetwork(mg[["a"]])`.
- New internal generic `remapCellIDs()` gives a subobject's cell IDs a sample
  prefix. Packages with their own data stores can register methods for it.

## bug fixes
- Renaming the samples of a `giottoMulti` now also renames the cells in a
  joint spatial network's unfiltered graph.

# GiottoClass 0.8.1

## changes

- `subset()` on a `giottoMulti` applies a predicate without `view =`, which
  it used to ignore. It is evaluated once, and the surviving cells are kept
  as a fixed set; a selection that follows the data belongs on a view.
- `mg[i]` keeps a multi's subset for the samples kept instead of clearing it.
  `mg[["a"]]` returns the child as stored.
- `mg[["a"]] <- g` adds or replaces a child only while the multi holds no
  joint results and no subset. It used to silently clear the subset, and only
  warned when a new sample was missing from joint results.
- A cell subset on a multi applies to one spat_unit (`spat_unit =`, default
  the active one), so spat_units with other cell IDs are no longer emptied.
  Samples left with no cells stay in the multi with their points and images,
  are named in a message and shown as `0 / n cells`, and are skipped by
  cell-keyed reads.
- A `giottoMulti` stores its default spat_unit and feat_type in its
  instructions, as a giotto object does, and every read uses them; before,
  `activeSpatUnit(mg) <-` was ignored by most getters. The default is set when
  the multi is built and re-checked when its samples or mapping change: the
  one every sample carries, or the one every sample already uses, or
  `cell` / `rna`. When none applies it warns, and calls that need the default
  fail until one is set with `activeSpatUnit()` / `activeFeatType()`.

# GiottoClass 0.8.0

## python
- Python is no longer looked for or started when giotto objects are created
  or loaded, and no Giotto Python environment is needed. Python tools run in
  worker R sessions with their own environment (`GiottoUtils::py_run()`,
  uv through `reticulate::py_require()`); `options(giotto.py_python =)` points
  them at an own Python. `to_simple_tif()` and the tifffile fallback of
  `tif_metadata()` run this way. Loading also works without conda.
- `installGiottoEnvironment()`, `removeGiottoEnvironment()`,
  `checkGiottoEnvironment()`, `set_giotto_python_path()` and
  `checkPythonPackage()` are deprecated. `createGiottoInstructions(python_path,
  no_python_warn)` and `loadGiotto(python_path)` only keep the path.
- The Python and package versions a tool ran with (`py_versions`, attached
  through `update_giotto_params()`) are recorded in the step's history record:
  `objHistory()` lists them and `saveGiotto()` keeps them.
- reticulate moves to Suggests. Requires GiottoUtils 0.2.11.

## breaking changes

- `gefToGiotto()` is removed: Giotto's `importStereoSeq()` reads Stereo-seq
  GEF files. rhdf5 is no longer suggested.
- **gsource only:** `getSpatialLocations()` on a `giottoMulti`
  returns `sample::cell_ID` IDs, the vocabulary of joint cell metadata and
  expression, instead of each sample's local IDs. The shape follows the
  space: in native frames or a `perSampleSpace` it is still a named list
  with one entry per sample, and a `combinedSpace` returns one
  `spatLocsObj` across its members (`samples =` narrows the members;
  naming a non-member is an error). A sample's own locations, with local
  IDs, are `getSpatialLocations(mg[["a"]])`. `spatValues()` can now read
  `sdimx` / `sdimy` from a multi.

- The Seurat, AnnData, SpatialData and Bento converters moved to GiottoConnect:
  `seuratToGiotto()`, `giottoToSeurat()`, `anndataToGiotto()`,
  `spatialdataToGiotto()` and `createBentoAdata()` are removed here, as are
  `seuratToGiottoV4/V5()` and `giottoToSeuratV4/V5()` (use GiottoConnect's
  `seuratToGiotto()` / `giottoToSeurat()`). `giottoToAnnData()`,
  `giottoToSpatialExperiment()` and `spatialExperimentToGiotto()` are removed
  too: GiottoConnect's versions write `.h5ad` without python and return one
  SpatialExperiment.
- `giottoToSpatialData()` is retired, with its python scripts `g2ad.py` and
  `g2sd.py`. Export to SpatialData will be revisited in GiottoConnect.

- `affine()` reads matrices in the standard pre-multiply convention by
  default (`pre_multiply = TRUE`): `c(x', y', 1) = A %*% c(x, y, 1)`, where
  earlier versions applied the transposed linear block. Pass
  `pre_multiply = FALSE` for the old reading. `affine2d` stores its matrix in
  the same convention. Objects saved by earlier versions are converted on
  load and place their images and spaces exactly as before.

## changes
- `analyzeData(x, featStatsParam, groups =, stats =)` takes `"sum3"` and
  `"sum4"`, the per-feature sums of cubes and fourth powers, for higher
  moments such as the kurtosis in local Moran's I variance. The default
  accumulators and their columns are unchanged.
- `createGiottoObject()`, `createGiottoObjectSubcellular()` and
  `readExprMatrix()` set data.table threads to `cores` only while they run;
  they no longer change the session setting. Requires GiottoUtils 0.2.12.

# GiottoClass 0.7.31

## changes

- Python scripts no package loads any more are removed from `inst/python`
  (Leiden, Louvain, Scrublet, SpatialDE, silhouetteRank, the legacy HMRF
  readers and a duplicate of Giotto's segmentation script); `g2ad.py`,
  `g2sd.py` and `tif_convert.py` remain.
- `reconnect()` on an image opened from the file it was made from keeps the
  stored intensity range and integer flag instead of sampling the pixels
  again. `loadGiotto()` no longer reads each image at full resolution when
  its file has no usable overviews (2.2 s per image on Atera's VRT images).

# GiottoClass 0.7.30

## bug fixes

- `setSpatialGrid()` takes the spatial unit, feature type and name from the
  grid object when they are not given. `loadGiotto()` failed on objects with
  a spatial grid (e.g. the starmap mini) with "attempt to select less than
  one element".
- `getMultiomics()` names the missing result in its error ("object
  'result_to_use' not found" before), and with `result_name = NULL` returns
  the first stored result. `setMultiomics()` notes when it replaces a result.
  Both looked the slot up with `feat_type` and `integration_method` swapped.
- `subsetGiotto()` drops multiomics results (e.g. from `runWNN()`) with a
  warning when it removes cells: they were kept unchanged, for every cell of
  the full object, and `runIntegratedUMAP()` then embedded the removed cells.
  `joinGiottoObjects()` lists them among the results it drops.

## changes

- Delaunay networks default to the `geometry` backend, which is much faster
  than `deldir`. On square grids the two can pick different diagonal edges;
  `method = "deldir"` (now in Suggests) reproduces earlier networks.

# GiottoClass 0.7.29

## changes

- `saveGiotto()` returns the object invisibly; use `g <- saveGiotto(g)`. A
  backed object can change in the save, which also records the snapshot it
  now matches in `@versions$snapshot`.
- `joinGiottoObjects()` and `createGiottoMulti()` keep the snapshots their
  inputs were last loaded from or saved as, so the result's first save names
  all of them as parents.

# GiottoClass 0.7.28

## new

- Methods can declare the paper to cite: a package defines `methodCitation()`
  for its param class. When the param is recorded with
  `update_giotto_params(attachments =)`, the citation is stored with the step
  and shown once per session (`options(giotto.cite = FALSE)` turns this off).
  `objCitations()` lists the citations of every step in an object's history,
  also from a `saveGiotto()` folder. `citeMethod()` shows one citation for
  functions that do not return a giotto object.
- `objUID()` returns the identifier a `giotto` object is given at creation,
  which stays with it through edits, copies, subsets, saves and loads. A
  `giottoMulti` now gets one of its own.

## changes

- `g[[..., drop = FALSE]]` and `sliceGiotto()` keep the object's uid,
  backend, views, spaces, parameters and `@misc`. A disk-backed object used to
  come back in memory.

# GiottoClass 0.7.27

## new

- Bin points carry their geometry: `bin_width`, `bin_offset` (from a bin's
  point to its centre) and `bin_overlap`, the rule `calculateOverlap()` uses
  for them unless told otherwise. `createGiottoBinPoints()` takes all three;
  readers set them for their platform. Objects saved earlier get the defaults
  (`NA`, `c(0, 0)`, `"inside"`) from `updateGiottoObject()`.
- `calculateOverlap()` on bin points takes `bin_overlap = "area"`: a bin goes
  to the one polygon holding its centre or, failing that, covering most of
  it, so every bin is counted once. `"inside"` (the bin's point) stays the
  default. The rule is `extract_bin_overlap()`; GiottoDisk applies it to
  store-backed bins.
- `binOverlaps()` gives the polygon of each bin from a stored overlap, for
  in-memory and store-backed bin points alike.
- `as.data.table()` on bin points takes `bin_id = TRUE`.

## changes

- Polygon constructors repair invalid geometries (such as self-intersecting
  outlines) by default: `make_valid` now defaults to the `giotto.make_valid`
  option, `TRUE` when unset. `options(giotto.make_valid = FALSE)` turns it off
  for every reader. Valid geometries are left as they are, and only the
  invalid ones are checked and repaired.

# GiottoClass 0.7.26

## new

- `createNearestNetwork()` records what it searched in the stored network's
  `@misc$nn_input`: the reduction and its name, the dimensions actually used
  (or the expression values and features), `k`, and the engine, `ef` and
  distance. A step that reuses a stored graph, such as `runUMAP()`, can now
  check that it was built from the same input; the name `kNN.pca` alone says
  only that it came from some PCA. The kNN kept with an sNN carries the same
  record. See the "Recorded inputs" section of `?createNearestNetwork`.

## bug fixes

- `createNearestNetwork(type = "sNN")` now passes `...` to the search behind
  the kNN it keeps (`keep_knn = TRUE`), as the other paths already did. Under
  `engine = "hnsw"`, `distance = "cosine"` used to be dropped there, so the
  kept kNN, and the sNN built from it, were searched with euclidean distance.

# GiottoClass 0.7.25

## new

- `objManifest()` and `objHistory()` also take a manifest or history already
  in hand, so it can be written (`file =`) or re-encoded
  (`output = "json"` / `"ndjson"`) without its object.

# GiottoClass 0.7.24

## new

- `objManifest(<path>)` and `objHistory(<path>)` also take a disk-backed
  project directory. It is detected as a source, and the snapshot is read
  through it (`name =`, the most recent by default).

# GiottoClass 0.7.23

## breaking changes

- `objManifest_json()` is removed. Use `objManifest(x, output = "json")`, or
  `objManifest(x, file = )` to write the file.
- `objHistory()` returns one record per step (`fn`, `params`, `status`,
  `error`, `diff`, ...) instead of `@parameters`' character vectors. It prints
  the same step view, now with the parameters as written (`1:30`) and the
  status of a failed step. `ghistory_records()` and `objHistory_ndjson()` are
  removed; use `objHistory()` and `objHistory(output = "ndjson")`.

## new

- `objManifest()` takes `output = "json"` and `file =`, and dispatches on
  `gAny`. A `giottoMulti` method is not written yet.
- `objManifest(<path>)` reads the manifest saved by `saveGiotto()` back,
  given the save folder or its `manifest.json`, without loading the object.
  It is the same as the live manifest at save time, so it can go to
  `manifestDiff()`.
- `objHistory()` is a generic on `gAny` with the same `output` and `file`, and
  `objHistory(<path>)` reads `history.ndjson` back from a save folder.

## changes

- Manifest JSON writes doubles with 17 significant digits and always with a
  decimal point, and keeps the finite values in an array numeric when others
  are `NA`, `NaN` or `Inf`, so a manifest reads back unchanged.

# GiottoClass 0.7.22

## new

- `fingerprint_data()` fingerprints BPCells and HDF5Array expression matrices
  from their handle: the delayed operations and the sizes of their backing
  files. The data is not read, and copying the files elsewhere keeps the
  fingerprint.

# GiottoClass 0.7.21

## new

- `fingerprint_data()` fingerprints functions by their code, so a payload
  holding one is no longer unfingerprinted. Values a closure captures are not
  seen.

## changes

- Manifests leave out CRS: polygon and point records drop `crs`, and image
  fingerprints no longer include it. Store-backed geometry no longer lists
  `crs` in `warnings`.

# GiottoClass 0.7.20

## breaking changes

- Manifest schema 0.2.0 replaces the unreleased 0.1.0. Each slot is a list of
  records, one per subobject, with its identity under `keys`: the arguments
  its getter takes. Metadata `columns` are keyed by column name.
- `objManifest()` drops `level` and `fingerprint`; every record is
  fingerprinted. Metadata level counts are opt-in with `levels = TRUE`.
- Manifest records no longer report sizes or extents (`shape`, `nnz`,
  `n_geom`, `extent`, ...), which cost a scan on disk-backed objects. Cell and
  feature counts stay in the summary block.

## new

- `fingerprint_data()`: the generic a payload representation, such as a
  disk-backed store, implements so manifests can fingerprint it.
- `objManifest()` reports the object's backing source, and views and spaces.
- `print()` on a manifest lists each slot's records by their keys.

## changes

- Fingerprints hash in-memory content in full. Metadata is fingerprinted per
  column, so `manifestDiff()` names the column an edit touched. Images are
  read at display resolution and keep their fingerprint through
  `saveGiotto()`.
- `manifestDiff()` says "no detected change (N items unfingerprinted)" rather
  than "no state change" when it could not see into a record, and states a
  subset once instead of listing every record it touched.

## bug fixes

- Manifest JSON keeps list fields such as `provenance` as arrays; a single
  value was written as a bare string.
- Two subobjects with the same identity are both kept in a manifest and
  reported in `warnings`; one used to overwrite the other in a diff.

# GiottoClass 0.7.19

## bug fixes

- `subsetGiotto()` (and `filterGiotto()`, which calls it) no longer replaces
  the points of feature types it does not subset. Each one received the
  points of the feature type before it, so after the default
  `feat_type = "rna"` an object's control-probe and codeword points were the
  `rna` points. Affects every object with more than one points feature type,
  in memory or disk-backed, since 0.5.1; re-run from before the subset to
  recover them.

# GiottoClass 0.7.18

## bug fixes

- A polygon set on a disk-backed object no longer keeps terra centroids next
  to its store. They did not survive a snapshot, so `filterGiotto()` and
  `subsetGiotto()` failed with "object 'poly_ID' not found" after
  `saveGiotto()`, for example with the cell outlines from a Stereo-seq
  reader. The centroids are derived from the store.

- `saveGiotto()` errors when `foldername` is not a single folder name (it
  contains `/` or `\`, or is `.` or `..`) instead of creating the nested
  folders. Parent folders go in `dir`.

# GiottoClass 0.7.17

## changes

- `loadGiotto()` on a backend-managed project directory first upgrades the
  directory to the layout the installed backend reads (`sourceUpdate()`), so
  a project saved by an older backend version loads instead of being
  refused. Needs `GiottoDisk (>= 0.0.0.6)` for such directories.

# GiottoClass 0.7.16

## new

- `spatialSmoothParam()`: `processData()` averages each cell's values with
  its neighbours' in a spatial network, counting edges in both directions.
  The giotto method writes the result as new expression values.
  `spatial_smooth_operator()` returns the cells x cells matrix it applies,
  for backends that smooth themselves.
- `featCorParam()`: `analyzeData()` returns the feature x feature
  correlation, Pearson from moment sums or Spearman. With
  `smooth = spatialSmoothParam()` it correlates the smoothed values, which a
  backend can do without storing them. `feat_cor_from_moments()` turns the
  sums into the correlation.
- `createMetafeats()` computes `"mean"` and `"sum"` scores for all modules
  in one product, so a disk-backed store is read once rather than once per
  module.
- `createMetafeats(stat = "zmean")` averages features after scaling each to
  mean 0 and standard deviation 1.

## bug fixes

- `createMetafeats(rescale_to =)` failed on a feature with the same value in
  every cell.
- `compatible_spatial_network()` checked only the `from` ends of the edges.

# GiottoClass 0.7.15

## changes

- `saveGiotto()` and `loadGiotto()` use qs2 instead of qs, which is archived
  on CRAN and no longer builds: `method = "qs2"` writes `gobject.qs2`. The
  `"qs"` method is removed and `.qs` saves are no longer read. qs2 replaces qs
  in Suggests and in the CI workflow.

# GiottoClass 0.7.14

## new

- `edgeStatsParam()` and an `analyzeData()` method for matrices return the
  per-feature sums over a spatial network that Moran's I, Geary's C and join
  counts are computed from. With `groups =` the result also carries the
  per-group sums and group-to-group edge tables a null conditioned on a cell
  grouping (library-size bins, cell types) needs.

# GiottoClass 0.7.13

## changes

- `giottoBinPoints` can be store-backed, as `giottoPoints` and `exprObj` are:
  on a backed object `@spatial` holds a GiottoDisk points store and `@counts`
  a GiottoDisk expression store. Its methods hand such objects to GiottoDisk
  (`calculateOverlap()`, `as.data.table()`, `crop()`, feature `[`), and
  `setFeatureInfo()` on a backed object writes in-memory bin points to the
  backend, as it does other feature info. `@counts` is typed `ANY`;
  in-memory bin points are unchanged.

# GiottoClass 0.7.12

## bug fixes

- `calculateOverlap()` of polygons with `giottoBinPoints` indexes the bins'
  counts directly instead of copying and joining the whole counts table. It
  also works where it failed: a bin inside two overlapping polygons (a
  data.table cartesian error), and bin points whose bins have no counts left,
  which put empty rows in the overlap and made `overlapToMatrix()` fail.

# GiottoClass 0.7.11

## bug fixes

- `resolveRecipe()` resolves `giottoBinPoints` as it does `giottoPoints`
  (space, then crops). A crop view, or any in-situ plot of a disk-backed
  object, holding bin points failed with "unable to find an inherited method
  for function 'resolveRecipe'".

# GiottoClass 0.7.10

## bug fixes

- `overlapToMatrix()` and `aggregateFeatures()` sum a points `count` column
  by default, as `calculateOverlap()` already detects one. They counted
  overlap rows unless `feat_count_column = "count"` was passed, so points or
  `giottoBinPoints` carrying counts were undercounted.
  `feat_count_column = FALSE` still counts rows, and on store-backed points
  `calculateOverlap(feat_count_column = FALSE)` now reaches the store method.

# GiottoClass 0.7.9

## changes

- The `gAny` virtual class is exported. It is the base class that `giotto`
  and `giottoMulti` share, so another package can define one method on
  `gAny` and have it apply to both.

# GiottoClass 0.7.8

## bug fixes

- `instructions()`, `instructions<-()`, `activeSpatUnit()` and
  `activeFeatType()` (and their setters) work on a `giottoMulti`. The multi
  always had an `@instructions` slot, but the methods were defined for
  `giotto` only, so anything that read plot settings from the object
  (`plotUMAP()`, `plotPCA()`, `dimFeatPlot2D()`, ...) failed on a multi. The
  multi's instructions are its own; the samples keep theirs. With no active
  spatial unit or feature type set, the default still comes from the mapping.
- `setGiotto()` works on a `giottoMulti`. It forwards each subobject to its
  typed setter, and those already handled the multi, but `setGiotto()` itself
  was defined for `giotto` only, so every analysis function that saves its
  result through it (`normalizeGiotto()`, `runPCA()`, ...) failed on a multi.
  Expression, metadata, dimension reductions, nearest-neighbor networks,
  spatial enrichments and cross-sample spatial networks are written to the
  multi. Locations, polygons, points and images are refused with the same
  error as their typed setters, because each belongs to one sample.
- `setGiotto()` with a list restores the `giotto.init` and
  `giotto.check_valid` options when one of the items fails. They were switched
  off for the loop and left off for the rest of the session.

# GiottoClass 0.7.7

## bug fixes

- `svkey()` takes `spat_enr_name` and forwards it. The class always had the
  slot, but the constructor didn't accept the argument and `@get` never passed
  it on, so a key couldn't point at a specific spatial enrichment.

# GiottoClass 0.7.6

## changes

- **`spatValues(svkey = )` takes a list of `svkey`s** and joins the results on
  `cell_ID`. Each key carries its own location, so one call can pull the same
  name from several places, such as `raw` and `normalized` expression, or a
  feature and a same-named metadata column. It's a full join. A value name
  returned by more than one key is prefixed with the key's list name, or, in
  an unnamed list, with its location (e.g. `raw_CD3E`). Keys must resolve to
  one `spat_unit`. `view`, `space` and `samples` apply to every key.

# GiottoClass 0.7.5

## changes

- **`spatValues()` gains `slot =`, mainly to scope the search to cell
  metadata** with `slot = "cell_metadata"`. Every other slot is already scoped
  by passing its name param (`expression_values`, `spat_enr_name`, ...), but
  cell metadata has no name to pass. An unscoped search checks expression
  first, so a metadata column that shares a feature's name returned the
  feature. `slot` also accepts the other slot names, which scope to that slot
  while leaving its item at the default. A `slot` that contradicts a name param
  is an error. `svkey()` takes and forwards `slot` too.
- **`calculateMetaTable()` computes its means in one grouped
  `analyzeData(featStatsParam)` call** instead of one pass per group, so a
  disk-backed expression store is read once rather than once per group. It
  reads the grouping columns with `spatValues(slot = "cell_metadata")`. The
  output is unchanged: same columns, same group and feature order, same values.

## bug fixes

- `calculateMetaTable()` with a single `selected_feats` entry no longer errors.
  The subset dropped the matrix to a vector.
- `calculateMetaTable()` names any `metadata_cols` missing from cell metadata.

# GiottoClass 0.7.4

## changes

- **`allMatrix`, `featStatsParam` and `cellStatsParam` are defined here**, moved
  down from Giotto together with the `analyzeData()` methods for the two
  stats params. They are arithmetic summaries with no analysis choice in them,
  and packages that cannot depend on Giotto need them: per-group means for
  cluster heatmaps and trees, for example. `allMatrix` gains `DelayedArray`
  and BPCells' `IterableMatrix` at load time when those are installed, as it
  did in Giotto. Giotto's `analyzeParam("feat_stats")` /
  `analyzeParam("cell_stats")` still build them. Construct them directly with
  `new("featStatsParam", param = list(...))`; `detection_threshold` defaults to
  `0`.

## bug fixes

- `analyzeData(<IterableMatrix>, featStatsParam)` with a `detection_threshold`
  above 0 no longer errors computing `mean_expr_det`. It clamped through the
  `allMatrix` threshold method, which assigns into the matrix and is not
  supported for BPCells matrices; it now calls `BPCells::min_scalar()`.

# GiottoClass 0.7.3

## bug fixes

- **A `resolveRecipe()` op is scoped to one `spat_unit` and `feat_type`**, given by
  the new `spat_unit =` / `feat_type =` arguments and defaulting to the active
  ones. The surviving cell set is computed in that unit's cell_ID vocabulary,
  and only subobjects in scope are narrowed; the rest are left untouched.
  Previously one set, computed in the active unit, narrowed every unit, so on
  an object whose units do not share IDs (cells and nuclei, say) every other
  unit came back empty. The getters resolve in the unit of the subobject they
  read, so `getSpatialLocations(g, spat_unit = "nucleus", view = )` narrows
  nuclei by their own coordinates. `resolveRecipe()` is plumbing for consumers of
  one scope; to narrow a whole object, use `subsetGiotto()` or `subset()`.
  - A filter step recorded against one `spat_unit` is an error when resolved
    for another. Filtering one unit by another's values is not supported yet.

- A crop drawn in a named space now clips points and images in that frame.
  The region was applied to them as recorded, in whatever frame they were
  returned in, so a crop drawn in one space and read in another (or in the
  native frame) clipped the wrong area. The region is now projected from the
  step's frame into the output frame first, through the new internal
  `project_region()`.

## changes

- **`resolveRecipe()` replaces `materialize()` and `resolveSubobject()`**, which were
  the same operation under two names, split at the point where one called the
  other. One generic now spans both levels of the walk: a container evaluates
  the recipe once and walks its slots, a subobject leaf applies the context it
  is handed. Dispatch is on `(x, coordinator)` and everything past `x` is
  passed by name — `resolveRecipe(g, view = "roi", space = "layout")`.
  - `materialize` was the wrong word, and an already-taken one: it is used
    elsewhere in the stack for pulling lazy or backed data into memory, which
    is the one thing this does not do — a resolved gobject's subobjects are
    still whatever they were. "Resolve" was already the subsystem's own verb,
    and the recipe is what it resolves. The name carries the noun because a
    bare `resolve()` collides with `future::resolve()`, which returns its
    input unchanged, so a script attaching future after Giotto would silently
    get an un-narrowed object.
  - **A leaf no longer takes the parent gobject.** It used it for exactly one
    thing, deriving the surviving cell_ID set, and that belongs at the
    container, which is the thing walking the nesting keys. A leaf now takes
    `keep`, `space` and `view`, so `resolveRecipe(myExprObj, co, keep = k)` is a
    unit test rather than a call needing a whole object graph. `keep` arrives
    as a promise, so a leaf that does not narrow by cell still never pays for
    it.
  - The per-leaf `.cache` lookup through `...` is gone with it: the value is
    computed once where it is known, which makes recomputation structurally
    impossible rather than merely avoided.
  - Removing the one use of a coordinator inside the space-application helper
    exposed that it had been threaded through the whole crop-carrier chain to
    reach it, and read nowhere else. Five internal helpers lose the argument.
  - **`resolveKeep()` is the seam a coordinator replaces.** It evaluates the
    view into the op's surviving cell set and dispatches on the coordinator.
    The set travels as a `viewKeep`, an environment with one form per
    coordinator that reads it: `vector`, a character vector, for the
    in-memory one; a backed coordinator can add a lazy query. A coordinator
    that extends another fills in the inherited forms as well as its own, so
    a subobject that falls through to an inherited leaf finds the form that
    leaf reads, and the set is evaluated once. It is an environment so an
    inherited form can be installed with `delayedAssign()` and computed only
    if a leaf reads it.
  - **A leaf that clips geometry is handed `spaces =`**, the object's
    `@spaces` list, and looks up a crop step's recorded frame there instead
    of reaching back into the gobject.
  - `resolveSubobject()`'s five-slot dispatch signature is gone. Every
    registration used only `(subobj, coordinator)`; the middle three were
    always `ANY`.
  - **`prepareIds()` is removed**, not deprecated. It was an exported
    identity transform with no call sites in any package, and the two
    companion generics its design note promised — one to apply a prepared ID
    set, one to translate a predicate — were never written. All three
    dispatched on the coordinator, which is now what the leaf generic
    dispatches on, so each coordinator's `resolveRecipe` methods do that work
    directly.
  - **Both old names keep working for one release.** `resolveSubobject()`
    forwards to `resolveRecipe()`, and the walk still routes through it for any
    coordinator that has not registered `resolveRecipe` methods yet — a coordinator
    registered outside this package has a release in which both names resolve
    before the alias is dropped. The routing test is whether a method is
    registered under the old name for that pair, not whether a `resolveRecipe`
    method exists — concrete coordinators inherit the in-memory one, so the
    latter is always true and would send backed data down the in-memory path
    without an error.

## docs

- `design_view_space.Rmd` gains the record for the `resolveRecipe()` merge: why the
  name changed, why `view` left the dispatch signature, and why a leaf is
  handed its context instead of the gobject.
- `crop()` on a gobject without `view =` now points to reading through
  `view =` on a getter or plot function, not to `resolveRecipe()`, which is
  plumbing.

# GiottoClass 0.7.2

## bug fixes

- `plot()` on a `spatialNetworkObj` failed with igraph's "Invalid vertex names"
  because it still indexed the coordinate columns the pre-0.6.0 edge table
  carried. A network stores edges between named cells and no geometry, so it
  now says that instead of guessing, and `plot(<spatialNetworkObj>,
  <spatLocsObj>)` draws it against the locations that supply the coordinates.

- `gpoly[ids]` and `subset(gpoly, cell_ids = )` errored with "argument is
  of length zero" on a `giottoPolygon` carrying overlaps, because the
  `subset()` method passes `feat_type = NULL` and the `":all:"` check did not
  allow for it. With no `feat_type`, a polygon subset keeps every overlap for
  the kept polygons, as `[` did before the method existed.

- A relative `save_dir` instruction is made absolute when it is set, through
  `createGiottoInstructions()` or `instructions<-()`. It was stored as given
  and resolved against the working directory at save time, so plots from a
  knitted document, a parallel worker or code after `setwd()` could land in a
  different folder from the one named. Objects saved before this keep their
  relative `save_dir` until it is set again.

## changes

- `selectSamples()` is removed. A view's sample step is recorded with
  `subset(mg, samples = , view = )`, which can record a filter in the same
  call, and `subset(mg, samples = )` without `view =` slices the multi. The
  spatial getters on a `giottoMulti` now honour a sample step: before, only
  `materialize()` did, so a view holding just a sample selection narrowed
  nothing when read through a getter. Sample names expand groups, several
  sample steps intersect, and an unknown name is an error.

- `getCellMetadata()`, `getExpression()` and `getFeatureMetadata()` on a
  `giottoMulti` take `view =`, as they already did on a `giotto`. The view's
  filter, crop and sample steps narrow the result whether it is assembled
  from the children or read from a joint slot; feature metadata passes
  through, since a view narrows cells. A view's sample step now also bounds
  its cell set everywhere a view resolves, so joint dimension reductions and
  spatial enrichments read through `view =` narrow by it too.

- Downsampling an image for display -- plotting a `giottoAffineImage`,
  coercing an image to `magick` or `EBImage`, and
  `convertGiottoLargeImageToMG()` -- now uses
  `terra::spatSample(method = "display")`, which reads from the image's
  overviews when it has them. `method = "regular"` ignored them: on a 10x
  JPEG-2000 `.ome.tif` read through its VRT, one downsampled read of the whole
  image took ~2.2 s and now takes ~0.03 s. Displayed pixel values now come from
  the overview level, so they are averaged rather than exact.
- Creating or cropping a `giottoLargeImage` samples the intensity range the
  same way, so opening a 10x JPEG-2000 `.ome.tif` no longer spends ~2 s on
  it. The estimate comes from block-averaged overview pixels and so
  under-reports outliers, so `max_intensity` comes out lower than before on
  images that have overviews. `plot(<giottoLargeImage>)` derives its default
  display range from the bit depth of `max_intensity`, so such an image can
  plot brighter by default -- on the Atera breast DAPI the range drops from
  0-16383 to 0-4095. Image layers in the ggplot-based spatial plots do not use
  `max_intensity` and are unaffected. Images small enough for terra to know
  their exact range, and images without overviews, are unaffected.
- **`n_threads_build` is gone from `hnswKNN()`, `kNNNetworkParam()`,
  `sNNNetworkParam()` and `createNearestNetwork()`.** The HNSW index build now
  always runs on one thread, and that is no longer a choice. It was briefly an
  argument whose only non-default value was the wrong one: a parallel build
  races on insertion order, and no seed can pin it, because the interleaving is
  not drawn from an RNG. On a 169,528-cell Atera section, two runs of an
  otherwise identical script with a parallel build disagreed on how many cell
  types there were -- 34 against 33, ARI 0.7998 -- while the serial build gave
  bit-identical neighbour lists across five runs. Passing `n_threads_build`
  still works and now warns, rather than being absorbed by `...` in silence and
  leaving the caller believing they had enabled something. `n_threads`, which
  controls the read-only search, is unaffected and stays parallel.

- **`createNearestNetwork(type = "sNN")` now keeps the kNN it was derived
  from**, under `kNN.<dim_reduction_to_use>`, controlled by the new `keep_knn`
  argument (default `TRUE`). An sNN is a transform of a kNN and the kNN is the
  expensive half, but it was previously computed, used once and dropped — so
  nothing else could share it, and anything wanting the same neighbourhood
  (`runUMAP()`, in particular) had to repeat an identical search. The search
  now runs once and both networks are built from it, which is what makes an
  embedding and a partition rest on one graph rather than on two that happen
  to agree. `.net_dt_knn()` gained the `nn_network` short-circuit
  `.net_dt_snn()` already had, and the validation both use is now shared.

- **`nnToUwot()`**, converting a `kNN`/`NN` object from `hnswKNN()` or
  `dbscan::kNN()` into the `list(idx =, dist =)` that `uwot::umap()` and
  `uwot::umap2()` take as `nn_method`. Two conventions have to be reconciled
  and uwot validates neither, so getting either wrong corrupts the embedding
  silently instead of erroring: uwot names the matrix `idx` where a `kNN`
  object names it `id`, and uwot requires each observation to be its own first
  neighbour -- it drops column 1 when fitting the local connectivity offset --
  where both search functions *remove* self-matches. Handing their output over
  unchanged discards every observation's true nearest neighbour. The converter
  refuses input that already carries self, and refuses unsorted distances.

- **`annotateSpatialNetwork()`'s two annotations are now independent, and both
  are optional.** A network stores only edges, so anything about the cells an
  edge runs between is attached rather than read back — and attaching a label
  and attaching a position turn out to be one operation on two sources: take a
  cell-keyed value, write it onto each end of the edge.
  - `cluster_column` is optional (was required) and resolves through
    [spatValues()], so a label may come from cell metadata, an expression
    feature, an enrichment score or any other slot that function searches. It
    was read straight out of cell metadata before.
  - `coordinates` (default `TRUE`, as before) attaches `sdim[xyz]_begin` /
    `_end`, read live from the spatial locations so a transform already applied
    to them is carried along. `spat_loc_name` says which locations to read;
    previously the default set was always used, which could attach the wrong
    coordinates on an object holding more than one.
  - `...` passes through to `spatValues()`.
  - Callers that want labels and no geometry can now skip the merge — seven of
    the eleven in-suite call sites never read the coordinates. Callers that
    want geometry and no labels, chiefly plotting, previously had no way to
    ask at all.
- The coordinate join is an **inner** one, which is what narrowing means for a
  network: an edge whose endpoint is absent from the locations has no position
  and is dropped, so narrowing the locations narrows the edges to the induced
  subgraph. Nodes are not the network's to supply — an edge table has no row
  for a cell with no edges — so a consumer takes its node set from the
  locations. Stated in `adr/0004` and the design article.

## docs

- `vignettes/articles/design.Rmd` arrives on this branch, and gains summary
  sections on multi-sample federation and on the view / space recipe layers.
- **Two new contributor articles**, `design_gmulti.Rmd` and
  `design_view_space.Rmd`, hold the design record for those two subsystems:
  what was decided, what was tried and removed, and what is deliberately left
  undone.
- The seven port-scaffolding documents in `vignettes/articles/` are retired.
  They were written to carry the gmulti / view-space port rather than to be
  read afterwards; the durable argument is in the three articles above, and
  status belongs to git.
- `vignettes/view_and_space.Rmd` is corrected where the subsystem moved
  underneath it: the recipe containers are classes holding plain steps,
  recording a space produces a `perSampleSpace` and a `combinedSpace` is
  declared, and a crop's frame lives on its step.

# GiottoClass 0.7.1

## changes

- **View and space recipes carry their own name**, through the same
  `nameData` virtual class every other named subobject uses. `giottoView` had
  no name at all and `giottoSpace` declared the slot itself; both now inherit
  it, which is what puts recipes in the `as.list()` / `setGiotto()` loop
  instead of beside it.
- `setGiotto()` accepts a `giottoView` or a `giottoSpace` and places it under
  the name it carries, the same way `setGiotto()` places a `giottoImage`. A
  recipe with no name is refused rather than given an invented key — a frame
  keyed by something nothing resolves against is worse than an error. Name it
  with `objName(x) <- ` or place it directly with `giottoView(x, "<name>") <- `.
- `objName()` / `objName<-()` work on both recipe kinds, inherited rather than
  written.
- `as.list(<giottoView>)` is now **name-keyed** — `list("<name>" = list(steps
  = ...))` — matching the space export and `@view` itself, so the export form
  states where a recipe belongs. The flat `list(steps = ...)` form a
  hand-written recipe takes is still accepted and arrives unnamed.
- Placing the same recipe under two keys now yields two recipes differing by
  name. The content round-trips unchanged; only the identity follows the key.
- **`+` composes any two recipes of a kind, and the result is always unnamed.**
  It previously refused two differently-named spaces, and on views it silently
  kept the left operand's name. Both are gone: composition says how to *build* a
  recipe, never where it belongs. Carrying a name through would let
  `setGiotto(x, a + b)` overwrite `a` — a destructive result from an operator
  that reads as constructive, and silent, because the write succeeds. Deriving a
  name instead only moves the problem, since a deterministic derivation
  overwrites itself on a repeat and a random one litters the slot. Name the
  result where you place it: `giottoSpace(x, "<name>") <- a + b`. Composing is
  therefore safe to do freely; only placing can overwrite.

No migration is needed: `@view` and `@spaces` have never appeared in a
released version, so no stored object holds a recipe.

# GiottoClass 0.7.0

## new

- **View and space recipes** — named records of *what* a narrowing or a
  coordinate transform means, resolved on read rather than applied when
  recorded, so one object can carry several competing narrowings and frames
  at once. A view is a chain of `filter` / `crop` / `samples` steps; a space
  is a chain of transform steps keyed by sample.
- `giottoView` and `giottoSpace` classes. A view holds `@steps`; a space
  holds `@spaces`, a collection of named frames keyed by sample. A `crop`
  step records the `space` its region was read in, alongside `region`,
  `relation` and `geom` — so a step states its whole question, two views
  naming different frames compose, and one view may crop in more than one
  frame. Access with `[` (class-preserving, so the result is
  still editable) and `[[` (extracts the plain form); append with the builder
  verbs or `+`; export with `as.list()`. `sp[i, j]` resolves the sample —
  named key, else the shared default, else an empty step list — so a
  transform can be appended to a sample that does not exist yet. The steps
  themselves stay plain tagged lists, which is what keeps a recipe
  serializable.
- `giotto` gains `@view` and `@spaces` slots. Objects saved by an earlier
  version gain both on `loadGiotto()` / `updateGiottoObject()`.
- Recipes are built by **recording onto a name**, not by a constructor.
  `subset()` and `crop()` gain `view =` (with `samples =`, `subset()`
  records a sample step on a `giottoMulti` view), and the
  coordinate-frame verbs (`spin()`, `spatShift()`, `affine()`, `flip()`,
  `rescale()`) gain `space =`. The first call naming a recipe creates it;
  later calls with the same name append. Read them back with `giottoView()`
  / `giottoViews()` / `giottoSpace()` / `giottoSpaces()`; the `<-` setters
  copy a recipe between objects or remove one, and validate what they are
  handed.
  A recorded recipe survives `saveRDS()` and reaches a parallel worker: the
  subset predicate is captured unevaluated and deparsed with its
  environment's values substituted in, and a crop region normalizes to WKT.
  `negate = TRUE` is folded into the recorded predicate, so a step always
  states the question it will ask.
- `samples =` on the `giottoMulti` transform methods scopes a recorded
  transform to named children, which is how a cross-sample layout is built.
  Omitting it records against every sample the space already keys. A name
  that is not a child of the object is rejected when the step is recorded,
  rather than creating a chain nothing resolves against.
- `crop()` gains `relation =` — the spatial predicate a crop step evaluates
  (`intersects`, `disjoint`, `within`, `covered_by`, `touches`, `contains`,
  `covers`, `overlaps`, `crosses`) — and `geom = c("centroid", "poly")`, which declares
  what represents a cell when the predicate is evaluated. Centroids are the
  conventional approximation and remain the default; `geom = "poly"` tests
  the cell polygon itself, and a cell straddling the region boundary is kept
  or dropped accordingly. The four predicates that are always `FALSE` against
  a point (`contains`, `covers`, `overlaps`, `crosses`) warn and promote to
  `geom = "poly"`; the step records the *effective* value, so a serialized
  recipe always states what it will do.
- `materialize()` collapses a recipe into a real object: the recorded steps
  are applied and the result no longer carries the view or space.
- `resolveSubobject()` resolves one subobject through an active view and
  space, so getters return recipe-consistent content. The getters and the
  transform generics thread `view =` / `space =` through to it.
- `spatRelate()` gains `SpatVector`, `character` (WKT), and `sf` methods on
  its `y` side, so a `giottoSpatial` `x` can be narrowed against any of them
  while keeping its carrier class. The `(giottoSpatial, SpatVector)` method
  delegates to whoever owns the geometry, so a disk-backed `@spatVector`
  dispatches to its own method and brings its own engines. `engine =` is
  validated rather than silently ignored: in memory only `NULL` / `"auto"` /
  `"terra"` are honoured, and naming a SQL engine fails instead of quietly
  returning a terra answer.
- `spatRelate()` on points narrows by bounding box before calling terra, and
  answers exactly from the bounding box alone when the region is an
  axis-aligned rectangle. `disjoint` is computed as the complement of
  `intersects`, which is both exact and the cheaper of the two.

- `giottoMulti` class — container federating several `giotto` objects into one
  analysable unit. Spatial information stays per-child; non-spatial content is
  shared at the parent. Constructed with `createGiottoMulti()`.
- `gAny` virtual class — dispatch tag shared by `giotto` and `giottoMulti`, so
  shared-domain methods can be written once. `giottoMulti` deliberately does
  not inherit from `giotto`, so a spatial method with no `giottoMulti`
  signature fails loudly rather than reading an absent slot.
- `spatIDs()` and `featIDs()` gain `giottoMulti` methods, returning globally
  namespaced (`sample::id`) IDs from the parent's identity registry. `local =
  TRUE` returns child-level IDs and `object =` restricts to named children.
- `subset()` method for `giottoMulti` narrows the joint analysis view to a set
  of global cell and/or feature IDs. Narrowing is recorded on `@cell_ID` /
  `@feat_ID` and applied when shared-domain getters read a joint slot; the
  identity registry and the children themselves are left untouched, so the
  un-subset object remains the widen-back handle. A change to the child
  population resets any recorded narrowing.
- `gmultiMapping()` / `gmultiMapping<-` — the `giottoMulti` federation
  declaration. Three axes (`spat_unit`, `feat_type`, and `values` for
  expression names) each map gmulti-level handles to per-sample child-level
  names. Every entry keys every sample, with `NA_character_` as the
  deliberate-skip sentinel; a keyed sample whose child cannot satisfy the
  entry errors loudly at read time, naming the sample and the remedies.
  Mapping edits invalidate joint content per affected universe, and expanding
  a handle's participation is blocked once its universe holds materialized
  joint content — drop the content, then re-declare.
- `gmultiGroup()` / `gmultiGroup<-` / `gmultiGroups()` and the `@groups` slot
  — register a name that refers to several samples at once. A group name is
  usable anywhere a sample name is (`samples =`, `object =`, every getter),
  so registering one adds no parameter to any signature. Groups may name
  other groups and resolve recursively, deduplicated in first-appearance
  order. A group and a child may not share a name; the clash is rejected at
  registration from whichever side arrives second. Membership is resolved
  when a group is *used*, so a group tracks the current child population —
  except on `@spaces`, which keys step chains by sample and therefore
  expands at record time. `@groups` is deliberately not pruned when a child
  is removed; a group naming a departed child errors at use, naming both.
- A `giottoMulti`'s default `spat_unit` / `feat_type` is now **combined**
  across children rather than taken from the first declared handle, which
  was the first child's. `@mapping` unions every child's handles, so the
  axis map is not a set of synonyms: the default is a handle every current
  child participates in, or the sole declared handle, and children that
  genuinely disagree are an error naming the handles and who carries each.
  Previously a heterogeneous federation silently routed every sample to the
  first child's convention. Naming a handle explicitly is unaffected.
- Shared-domain getters (`getExpression`, `getCellMetadata`,
  `getFeatureMetadata`) gain `giottoMulti` methods: the joint slot is read
  when populated, otherwise content is assembled from children per the
  mapping, with `sample::id` global IDs. New args: `samples =` slices to
  named samples (also reachable as a `"sample::name"` prefix on `name =`),
  and `on_missing = c("error", "drop", "fill")` governs children that cannot
  contribute and mismatched feature panels / metadata columns — silent
  partial federations are gone. Assembled objects carry the federation
  handles on their identity tags (`spat_unit`, `feat_type`, `name`,
  `provenance`) and, for expression, a participation stamp on `@misc`.
- Spatial-domain accessors (`get/setSpatialLocations`, `get/setSpatialNetwork`,
  `get/setPolygonInfo`, `get/setFeatureInfo`, `get/setGiottoImage`) gain
  `giottoMulti` dispatch. **Getters resolve parent-first**: multi-level
  content when the slot holds what was asked for, otherwise a named per-child
  list, scoped by `samples =`, with any active narrowing applied either way.
  Passing `samples =` is an explicit request for per-child content and skips
  the parent level.
- **Breaking: `giottoMulti` setters write at the multi level only.** The
  `object =` write target is removed from all five, along with any way to
  reach a child through a setter — passing `object =` or `samples =` is
  refused by name rather than ignored. A `giottoMulti` is for combined
  analysis, whose artifacts are single items pulled from the parent; a
  per-child write would put a select-sample output in the same slot namespace
  as an all-sample one with nothing recording which is which. To change one
  sample, edit that child and put it back: `mg[["<sample>"]] <- <child>`.
- `@spatial_network` is the **only** multi-level spatial slot, and the test is
  whether the artifact can be decomposed into per-sample pieces: a cross-sample
  edge cannot, while a location, polygon, point or image each belong to exactly
  one sample. So `setSpatialLocations()`, `setPolygonInfo()`, `setFeatureInfo()`
  and `setGiottoImage()` on a `giottoMulti` refuse and point at the child.
  Holding per-sample content at the parent would make its owning sample a
  `sample::` prefix on a string rather than where the thing lives.
- `giottoMulti` container surface: `as(g, "giottoMulti")`, `mg[i]` child
  selection (joint slots and mapping pruned to survivors), `mg[[name]] <-`
  child add/replace with mapping auto-seeding for the new sample,
  `names(mg) <-` rename (rewrites `sample::id` keys across joint slots and
  the mapping), and a `show()` method summarizing children, narrowing state,
  joint slots, and the mapping.
- `combineMetadata()` and `combineCellData()` accept a `giottoMulti`,
  returning named per-sample tables with joint-only metadata columns merged
  in through the access layer.
- `annotateGiotto(replace = FALSE)` merges into an existing annotation column
  instead of replacing it: a row the new mapping resolves is overwritten, a
  row it yields `NA` for keeps what it had. Annotation can then be refined in
  passes rather than rebuilt in one vector.
- `addCellMetadata()` and `addFeatMetadata()` refuse positional input on a
  `giottoMulti`. The case this is for is a value computed through a view or
  from a subset of samples and then written back: it describes a narrower
  population than the joint metadata it lands in, so its row position lines
  up with nothing, and the lengths can still agree — which is what made the
  misalignment silent. Name it with cell / feature IDs, or pass a table
  carrying the ID column, and the existing key-based merge aligns it.
  **Any caller that hands one of these a bare vector now fails loudly on a
  multi** rather than mis-assigning; this is deliberate, and such callers
  should carry their IDs. A plain `giotto` is unchanged and keeps the
  positional fallback with its warning.

## bug fixes

- **`materialize()` accepts `view = NULL`.** `view` and `space` are
  independent knobs, but the generic only dispatched on `view = "character"`,
  so asking for a frame without also naming a view failed on dispatch.
  Everything below the dispatch already read a NULL view as "no narrowing",
  so this lets an existing request through rather than adding a code path.
- **The `combine*` family no longer swallows `view` / `space` on a
  `giottoMulti`.** `combineCellData()` declared both and forwarded neither to
  its per-child loop, so a view or frame named on a multi was silently
  ignored — the wrong cells, or the native frame, returned without an error to
  notice. These functions are the layer plotting reads through, so the result
  was a plot quietly drawn on the wrong data. Both now resolve at the parent
  before the loop, which is the only place they can resolve: a view is keyed
  by `sample::id` against joint metadata, and a `space` is a name the parent
  owns that a child cannot look up.
- `combineMetadata()` gained `view` / `space`. It had neither, and is the
  function the majority of plotting paths call.
- **`combineFeatureOverlapData()` reads a disk-backed points carrier.** It
  reached for `.spatvector_to_dt()` directly, which is only the in-memory half
  of `as.data.table()`, so it was the single site in the combine family that
  opted out of the coercion seam — and the only thing standing between a
  backed object and `spatInSituPlotPoints()`. It now converts through
  `as.data.table(pts, geom = "XY")` and filters afterwards, since `$` and
  logical `[` are carrier-specific spellings while a `data.table` filter is
  not. **Output change:** the returned table no longer carries terra's
  `geom` / `part` / `hole` bookkeeping columns, which nothing consumed; what
  remains is the shape `combineFeatureData()` already returned, so the two
  branches of `spatInSituPlotPoints()` now agree.
- **A `combinedSpace`'s membership is now closed in practice, not just in
  documentation.** An unscoped ("broadcast") step recorded onto one is expanded
  to its members at record time, so a sample outside the layout is no longer
  transformed as if it were in it. The member names are written into the step,
  so the recipe states its own scope and `as.list()` round-trips it. Recording
  an unscoped step onto a `combinedSpace` with no members is an error — it would
  reach nobody. A `perSampleSpace` is unchanged: its membership is open, and a
  broadcast reaching a sample that appears nowhere in the recipe is what it
  means.
- **Recording a transform onto an unused space name now creates a
  `perSampleSpace`**, not a `combinedSpace`. A `combinedSpace` is
  declaration-only: `giottoSpace(mg, "atlas") <- combinedSpace(c("a", "b"))`.
  The kind decides job size, and only the per-sample size round-trips — it
  writes one artifact per child, which is the shape reading per child hands
  back, whereas a combined job writes one artifact at the parent and there is
  nowhere to put per-sample content back there. `samples =` does not decide
  the kind either way: scoping says which samples move, not whether they
  interact.
- **The `":default:"` space sentinel is removed.** The native frame — the one
  the data is already in — has no name: `space = NULL` is it. A sentinel was a
  second spelling of a value R already has, and since a transform recorded
  onto the native frame would stop it being native, the name could only ever
  stand for an empty recipe. `giottoSpace(g, ":default:")` now reports an
  unregistered space like any other unknown name.
- **A `combinedSpace` now builds one spatial network spanning its samples**,
  written to the `giottoMulti`'s `@spatial_network` with the children left
  untouched, instead of N independent per-sample networks in a shared frame.
  Cross-sample edges — the reason a combined frame exists — were never built
  before. A `perSampleSpace` still builds one network per child.
- `createSpatialKNNnetwork()` and `createSpatialDelaunayNetwork()` no longer
  fail with `incorrect number of dimensions` on a `giottoMulti`.
- **All three network entry points now record the coordinate frame in the
  default name.** `createSpatialKNNnetwork()` and
  `createSpatialDelaunayNetwork()` applied a frame without naming for it, so a
  framed build silently overwrote the native one under the same key. A framed
  build is now `scaled2x_knn_network` beside `knn_network`. Default names are
  otherwise unchanged.
- `createSpatialNetwork()` on a `giottoMulti` dropped `space =` on the way to
  each child, so a per-sample frame build ran in the native frame. Each child is
  now handed the frame narrowed to itself.
- `createSpatialKNNnetwork()` and `createSpatialDelaunayNetwork()` gain
  `default_name =`, the fallback used when `name` is `NULL` before the frame
  prefix is applied. Their `name` defaults change from a literal to `NULL`; the
  resulting default names are unchanged.
- **`view =` on a `giottoMulti` is evaluated at the parent and nowhere else.**
  The spatial getters forwarded the view *name* to each child, which looked it
  up in its own empty `@view` and failed with `no view named`. A view resolves
  once on the multi — filters read joint metadata, crops read fused coordinates,
  both keyed by `sample::id` — to one global allow-list that narrows every
  child's output. Content with no cell axis (points, images) is cropped
  geometrically at the parent, on content the child already returned in the
  frame. A standalone `giotto` still resolves its own view unchanged.
- `space =` on a `giottoMulti` getter resolved the frame name against each
  *child*, whose `@spaces` is empty, so reading in a frame the multi plainly
  had failed with `'<name>' is not a registered space`. The four spatial
  getters that take a frame now resolve it once on the multi and hand each
  child the frame narrowed to itself. A public `space =` takes a registered
  name, never a `giottoSpace` handle: an object must own the frames it works
  in, or an artifact built in one records a frame name that resolves against
  nothing. Register a detached space first with `giottoSpace(x, "<name>") <- sp`.
- `saveGiotto()` now refuses an in-memory `giottoMulti` with a message saying
  why, rather than failing on a missing slot. A multi needs a per-child terra
  export pass and a loader that agrees on the layout; a multi with a `@source`
  is unaffected and still goes to `GiottoDisk::snapshotSave()`. See #407.
- Narrowing a `giottoPolygon` or `giottoPoints` left `@unique_ID_cache`
  holding the pre-narrowing IDs, so `spatIDs()` / `featIDs()` reported IDs
  the geometry no longer contained. Reachable through `getPolygonInfo()` and
  `getFeatureInfo()` on a narrowed `giottoMulti`, and through
  `resolveSubobject()` under an active view.
- `relate()` on a `spatLocsObj` `x` errored with
  `x = "data.table", y = "SpatVector"`. The `as.points()` coercion was
  overwritten one line later, and the `y` branch guarded on `x`.
- `annotateGiotto()` no longer aborts when a cluster value has no annotation.
  An `NA` in the cluster column is a cell the clustering never placed rather
  than a cluster without an annotation, which is normal wherever the metadata
  population is wider than the analysis pool. Unmapped cluster values and
  unused `annotation_vector` keys are now both reported and the affected rows
  become `NA`, where an unmapped value previously interrupted the call. The
  mapping is also a single vectorized lookup rather than a per-row walk.

# GiottoClass 0.6.0

## new

- `radiusNetworkParam()` builds a fixed-radius spatial network: every pair of
  nodes within `eps` is joined, so degree follows local density rather than
  being fixed as it is for kNN. Backed by the exact `dbscan::frNN`.
  `minimum_k` keeps a floor of nearest neighbours for nodes whose radius is
  empty, which otherwise drop out of the network entirely. Previously the only
  route to a distance-based network was kNN with a large `k` plus a
  `maximum_distance` filter, which reproduces the same graph but only once `k`
  reaches the largest neighbour count within the radius -- below that it
  truncates silently, and the `k` needed is not knowable without computing it.
- `createSpatialNetwork(method = "radius", radius = )` reaches
  `radiusNetworkParam()` from the spatial wrapper, which previously offered
  only `"Delaunay"` and `"kNN"`.
- `objManifest()` returns a machine-readable inventory of a `giotto` object:
  identity, a summary block, and a slot-by-slot description nested as the
  object nests it. Derived on demand, so it cannot go stale. `level = "full"`
  adds content fingerprints. `objManifest_json()` serializes it against the
  schema in `inst/schema/giotto-manifest-0.1.0.json`.
- `manifestDiff()` compares two manifests and reports what changed, as data and
  as one sentence. Pure: manifests in, diff out. Use `level = "full"` on both
  sides to see a step that overwrote content in place: re-running a clustering
  or a normalization leaves every shape and name identical, so only the
  fingerprints move.
- `@parameters` entries now carry a structured record (`step_id`, `fn`,
  `params`, `timestamp`, `seed`, `status`, `diff`) as an attribute; the
  character entry every existing reader expects is unchanged. `params` holds
  the deparsed argument expressions, so `1:30` is no longer recorded as `1`.
  Read them with `ghistory_records()` or `objHistory_ndjson()`.
- `recordGiottoStep()` logs a failed call or a change made outside a logging
  function (`status = "error"` / `"unattributed"`).
- `giotto` objects carry a `uid` in `@versions`, minted at creation and kept
  through copies and save/load.
- `saveGiotto()` writes `manifest.json` and `history.ndjson` beside the saved
  object. Requires \pkg{jsonlite} (Suggests); skipped when absent.
- `hnswKNN()` restored to GiottoClass, so `createNearestNetwork(engine =
  "hnsw")` works again. It had errored with `'hnswKNN' is not an exported
  object from 'namespace:GiottoDisk'` since 2026-08-11, when {GiottoDisk}
  removed the function intending to move it here and the move did not land,
  leaving `.nn_search()` calling a function that existed in neither package.
  Requires \pkg{RcppHNSW} (Suggests); `engine = "dbscan"` remains the default
  and is unchanged.
- `ef` and `n_threads_build` are now exposed on `kNNNetworkParam()`,
  `sNNNetworkParam()` and `createNearestNetwork()` rather than only reachable
  through `...`. Both apply to `engine = "hnsw"` and are ignored by
  `"dbscan"`, so engines can be swapped without changing the call.
    - `ef` (default `200`, was `50`) is the recall/speed dial. Measured on a
      158,662-cell Xenium sample at `k = 30`: `ef = 50` reproduced 99.225% of
      the exact network's undirected edges, `ef = 200` reproduced 99.995%, for
      2.30s against 2.83s.
    - The index build is always single-threaded and this is not adjustable.
      Only the build is nondeterministic -- concurrent insertion makes the
      graph depend on thread interleaving, while the search is read-only and
      deterministic at any thread count, so `n_threads` stays parallel.
      Costs 2.82s -> 11.8s, still 6.8x faster than the 79.85s exact
      `dbscan::kNN()`, with accuracy unchanged (recall 0.999980).
    - An `engine = "auto"` that selects by dataset size is planned; for now
      prefer `"dbscan"` on small data, where it is both exact and faster.

- `giotto` class gains a `source` slot for attaching a `gsource`-inheriting
  backend manager (see {GiottoDisk}).
- `createGiottoObject()` gains a `backend` param: accepts a filepath or a
  `gsource` object.
    - filepath is converted to a `GiottoDisk::gDirSource` automatically.
    - if `backend = NULL` -- the usual in-memory path is used.
- `saveGiotto()` and `loadGiotto()` now delegate to
  `GiottoDisk::snapshotSave()` / `GiottoDisk::snapshotLoad()` when a
  `gsource` backend is attached to the object. `foldername` and `dir` params
  are ignored in that case.
- On-disk persistence via `GiottoDisk::sourceWrite()` is now triggered inside
  `set_expression_values()`, `set_polygon_info()`, and `set_feature_info()`
  when a `gsource` backend is present.
- `createNetwork()` is now an S4 generic with method dispatch on
  `matrix`, `spatLocsObj`, `dimObj`, and `giotto` inputs.
- `networkParam` virtual class with concrete constructors
  `kNNNetworkParam()`, `sNNNetworkParam()`, and `delaunayNetworkParam()`
  configure `createNetwork()` calls. The legacy `type` string arg is
  superseded by passing a `*NetworkParam` object.
- `spatRelate()` generic — filter-form complement to `relate()`: returns `x`
  narrowed by a spatial predicate rather than a relation matrix. Eager method
  on `(giottoSpatial, giottoSpatial)` wraps `relate() + subset`; the on-disk
  lazy form lives in GiottoDisk via methods on `parquetGeomBase`.
- `as.igraph()` works on `spatialNetworkObj` and `nnNetObj`, registered on
  {igraph}'s generic. `@network` holds the graph directly, so this is an
  accessor rather than a construction and returns the slot unchanged. When the
  slot is backed, the contents are handed to `as.igraph()` again and dispatch
  finds the backend's own method -- {GiottoDisk} registers one for
  `parquetEdgeStore`. This is how a backed network should be read from here,
  rather than by naming a package GiottoClass only Suggests.


## performance

- `edge_distances()` is vectorized. It called `stats::dist()` once per edge,
  through a `2 x d x E` array built with an extra `aperm()` copy; it now makes
  one pass over the endpoint rows. Measured 556x faster at 600,000 edges. All
  network backends funnel through it, so this is what dominated once a fast
  triangulation was in use: Delaunay via `geometry` at 20,000 points went 0.47 s
  to 0.14 s. Results agree with the old implementation to ~1e-16 rather than
  bit-exactly -- `stats::dist()` and `sqrt(rowSums(...))` accumulate in a
  different order -- which is only observable for an edge sitting exactly on a
  `maximum_distance` cutoff. Non-euclidean metrics keep the general path.
- kNN networks no longer recompute distances when `maximum_distance` is set.
  `dbscan::kNN` already returns them and the recompute went through the
  per-edge loop above, so asking for a cutoff cost 11x: at 50,000 points a
  spatial kNN network went 1.89 s with a cutoff against 0.17 s without. Both
  are now ~0.19 s. Using the search's own distances is also the self-consistent
  choice -- the cutoff now filters on whatever metric the search used.

## bug fixes

- `getSpatialNetwork(output = "networkDT")` and `output = "igraph"` now work when
  the network is a GiottoDisk `parquetEdgeStore`, which is what a backed project
  holds. Previously the store was handed straight to `as.data.table()` and the
  call failed with *cannot coerce class parquetEdgeStore*, so every consumer of
  the edge table -- `annotateSpatialNetwork()`, and `cellProximityEnrichment()`
  built on top of it -- was unusable on a backed object. The `networkDT` form
  renames the store's `from_id`/`to_id` to the `from`/`to` that the rest of the
  suite expects.
- `getNearestNetwork(output = "data.table")` and `output = "igraph"` gained the
  same store handling; both previously failed with *Must provide a graph object*
  on a backed project. The two accessors now share one reader so they cannot
  drift apart again.
- `createNetwork()` on a `giotto` object with a `radiusNetworkParam` now
  measures `eps` in spatial coordinates. It inherited the nearest-neighbour
  method, whose default is `space = "expression"`, so a radius given in microns
  was silently applied to PCA coordinates. Pass `space = "expression"` for the
  old behaviour.

## changes

- Network construction now reports when nodes are left with no edges: "N of M
  node(s) have no edges and are omitted from the network". Such a node is not a
  vertex of the resulting graph, so it silently disappears from every
  downstream result -- proximity enrichment, motifs, neighbourhood composition
  -- and the analysed cell count quietly stops matching the input. This is easy
  to cause by accident, since the Delaunay default `maximum_distance = "auto"`
  trims long edges and on a clustered section can strand a few hundred cells.
  Behaviour is unchanged; it is now visible.

## documentation

- `createSpatialDelaunayNetwork()` gained a *Choosing a Delaunay backend*
  section. All three backends return the identical triangulation (the same
  149,978 edges on 50,000 uniform points), but `deldir` -- the default -- is
  the slowest by orders of magnitude: 21.1 s against `delaunayn_geometry`'s
  0.20 s at 50,000 points, and ~363 s against 0.94 s at 200,000, where it also
  peaks at 2.9 GB against 0.24 GB. The default is unchanged; the recommendation
  is now written down.

## internal

- `.calculate_distance_and_weight()` removed. It had no callers anywhere in the
  suite and contained a `by = seq_len(nrow())` per-row `stats::dist()` loop --
  unreachable, but a trap for whoever wired it up next.

## changes
- `.ome.tif` and other tifs GDAL cannot open directly are now read through a GDAL VRT built over their JPEG-2000 tiles, so JPEG-2000 images load without python. This covers every 10x Xenium morphology image, and Aperio SVS whole-slide images. `to_simple_tif()` is unchanged and remains the fallback for qptiff and other codecs.
- `tif_metadata()` reads the XML from the `ImageDescription` tag in R. \pkg{tifffile} is only needed now for formats that keep their metadata in private binary tags (lsm, fluoview, nih, micromanager).
- `createGiottoPolygon()` on a JPEG-2000 mask now takes the mask workflow. It previously fell through to the vector-file workflow and failed there, because GDAL's missing-codec warning aborted the raster branch.

- `h5_file` param in `createGiottoObject()` is deprecated; use `backend`
  instead.
- `overlapInfo` class exported as an extension point.
- `updateGiottoObject()` now upgrades pre-0.6.0 objects to initialize the
  new `source` slot, and migrates `spatialNetworkObj` / `nnNetObj` to the
  new igraph-based storage (see breaking changes).
- `createNearestNetwork()`, `createSpatialDelaunayNetwork()`, and
  `createSpatialKNNnetwork()` are now thin wrappers over `createNetwork()`.
  Behavior is preserved.
- `spatIDs()` gained an `igraph` method, and the `spatialNetworkObj` /
  `nnNetObj` methods now forward to whatever `@network` holds rather than
  testing its class. A backed network is reached by its own class registering
  a `spatIDs()` method. Results are unchanged.
- `as.data.table()` methods added for `spatialNetworkObj` and `nnNetObj`,
  returning the edge table. Same re-dispatch shape as `as.igraph()`.

- `networkParam` objects are now list-backed like the other four param
  families, so their parameters are reached with `$` and offer autocomplete via
  `.DollarNames()`. `kNNNetworkParam(k = 30)$k` works; previously `$` returned
  `NULL` for every name, because these were the one family declaring typed
  slots instead of using `@param`. The `@param` slot was consequently dead on
  every network param and is now the storage.
  - **Breaking:** `param@k` and friends no longer work -- use `param$k`. No
    slot other than `@param` remains on `kNNNetworkParam`, `sNNNetworkParam`
    or `delaunayNetworkParam`.
  - What the slot types used to catch is now caught by `checkmate` in the
    constructors, and closer to the call site: `kNNNetworkParam(k = "banana")`
    reports a failed assertion on `k` rather than an invalid-object error. The
    types were never structural -- `dbscan` and the edge filter truncate
    doubles internally, so an un-coerced `k` produced identical networks.
  - `.DollarNames()` unions the params a class takes with those actually set.
    Assigning `NULL` drops an entry as it does in the other families, so the
    set alone would hide any param left at a `NULL` default -- kNN's
    `maximum_distance` is one, and it completes regardless.

## breaking changes

- Network subobject storage migrated from `data.table` to `igraph`:
    - `spatialNetworkObj`: `@networkDT` → `@network` (igraph),
      `@networkDT_before_filter` → `@unfiltered` (igraph)
    - `nnNetObj`: `@igraph` → `@network`
    - `updateGiottoObject()` migrates serialized pre-0.6.0 objects. The
      same migration runs on-load via `initialize()` so legacy subobjects
      passed to setters (`setSpatialNetwork()`, `setNearestNetwork()`)
      are upgraded transparently.
- `getSpatialNetwork()` `output` choices changed:
  `"networkDT_before_filter"` → `"unfiltered"`; new option `"igraph"`
  returns the underlying graph directly.
- `spat_net_to_igraph()` removed. It was exported here but never called here:
  its only callers were `Giotto::spatialSplitCluster()` and
  `Giotto::identifyTMAcores()`, and its contract -- undirect with
  `mode = "each"`, strip edge attributes -- served their clustering helpers
  rather than any general coercion. It now lives in {Giotto} as an internal.
  Use `as.igraph()` for the graph a network subobject holds; it returns the
  slot unchanged, matching `getSpatialNetwork(output = "igraph")`. Undirect
  with `igraph::as_undirected()` if that is wanted.
- Removed exported helpers `convert_to_full_spatial_network()` and
  `convert_to_reduced_spatial_network()`. The edge table is now an
  igraph; use `igraph::as_data_frame(net, what = "edges")` if a
  data.table form is needed.
- Geometric-transform methods (`flip()`, `spatShift()`, `t()`, `spin()`,
  `rescale()`, `affine()`) are no longer defined on `spatialNetworkObj`.
  Graph topology is invariant under these transforms; gobject-level
  walkers skip the spatial-network slot.
- `create_average_detection_DT()` removed. No callers remained in the suite
  once Giotto's gini markers moved onto
  `analyzeData(x, analyzeParam("feat_stats"), groups = )`, whose `perc_cells`
  column is the same statistic. `create_average_DT()` is retained because
  `create_cluster_matrix()` needs it and GiottoClass cannot depend on Giotto,
  but it duplicates that verb's `mean_expr` and should not be used in new code.

## bug fixes
- `createGiottoPolygon(make_valid = TRUE)` now has an effect on `data.frame`
  input. The `data.frame` method declared `make_valid` but never forwarded it,
  and `.evaluate_spatial_info()` ignored it on the table branch, so the
  argument was accepted and dropped. Only file and `SpatVector` input were
  ever made valid.
- Making polygons valid no longer shifts the attribute table. `makeValid()`
  drops geometries that GEOS repairs into lines, but leaves their attribute
  rows in place, so every `poly_ID` after the first dropped polygon named the
  wrong geometry. Affected `combineGeom()`, z-stack aggregation, `spatQuery()`
  and `createGiottoPolygon(make_valid = TRUE)`, which previously errored
  instead. Degenerate polygons are now dropped with their attributes and
  reported by `poly_ID`.
- Polygons built from a `data.frame` now warn, naming the `poly_ID`s, when a
  ring has too few vertices to close.
- `instructions()` and `instructions<-()` no longer emit a deprecation
  warning on every access. They were implemented on top of the deprecated
  `showGiottoInstructions()` / `readGiottoInstructions()` /
  `changeGiottoInstructions()` / `replaceGiottoInstructions()`, so each read
  or write raised the warning belonging to a function the caller never used.
  The implementation now lives in internals; the four deprecated functions
  remain exported and keep warning, but only for code that calls them
  directly.
- `spatIDs()` on an in-memory `spatialNetworkObj` returned `character(0)` for
  every network. It read `@network` as the `from`/`to` table the slot held
  before 0.6.0; `$` on an igraph is `NULL`, so a 855-edge network reported zero
  nodes. The disk-backed branch was unaffected.
- `spat_net_to_igraph()` failed with *please supply names for attributes*, from
  the same cause, and took its only two callers with it:
  `Giotto::spatialSplitCluster()` and `Giotto::identifyTMAcores()` were
  unusable on any in-memory spatial network. The function has since moved to
  {Giotto} (see breaking changes); both callers work again.
- `tif_metadata(node =)` returns a one-row `data.frame` when exactly one node matches, rather than transposing it into a single column.

- `create_average_DT()` now selects each group's cells by `cell_ID` rather than
  by position. It fetches the expression matrix and the cell metadata
  independently, and nothing guarantees the two share a cell order. Where they
  diverged, cells were labelled with another cell's group. **Results will
  change for affected objects**; they were wrong before.
- `createGiottoPolygonsFromMask()` no longer loses polygons and `poly_ID`s when
  `mask_method = "single"` is used on a mask that encodes its background as a
  value instead of `NA`. Polygon parts are now indexed across mask values, so
  parts of different values no longer collide.
- `loadGiotto()` can read back a `giottoPolygon` or `giottoPoints` whose
  `SpatVector` has no attribute columns, which previously failed with
  `[names<-,SpatVector] incorrect number of names`.
- `createGiottoPolygon()` and `createGiottoPolygonsFromDfr()` no longer depend
  on the row order of their `data.frame` input. Vertices are now grouped by
  `poly_ID` before the `SpatVector` is built; input ordered by coordinate
  instead of by polygon previously produced too many polygons, with the
  attributes -- and so `poly_ID` -- dropped. Attributes that do not align with
  the geometries now raise an error instead of being discarded silently.
- fix "unused argument (ids = FALSE)" when subsetting a `giottoPolygon` object
- skip 0-entry `giottoPoints` in subset paths
- documentation fix in `methods-extract`

## enhancements

- `addCellMetadata()` and `addFeatMetadata()` now auto-detect a `cell_ID` /
  `feat_ID` column on `new_metadata` (including the column auto-added from a
  named vector) and route through key-based merge regardless of the caller's
  `by_column` value. Positional `cbind` is fragile when input row order does
  not match metadata row order; the key-based path is safe by construction.
  Positional input without a key column still works for backwards compatibility
  but now emits a warning so callers can opt in to safe alignment.
- Slot-accessor S4 generics widened with contract-stable formals
  (`spat_unit`, `feat_type`, `name`, `polygon_name`) so IDE autocomplete
  surfaces them past `gobject`. Setter method defaults for `name`
  (`"raw"`, `"pca"`, `"sNN.pca"`, `"enrichment"`, `"cell"`) moved out of
  the formals and into an explicit body-side fallback after
  `read_s4_nesting()`, allowing `name` on the generic without breaking
  the "user-supplied vs subobject-derived" resolution. `match.call`-based
  detection replaced with plain `is.null(name)` throughout.
- `getExpression` adopts `name` as the canonical formal alongside
  `values` (now a back-compat alias); they error if both supplied and
  differ.
- accessor generic formals aligned to one shared contract. Three generics
  deviated from it, which mattered once the formals moved onto the generics
  (S4 requires methods to match the generic's shared formal names and order,
  so the odd ones out could not be written against the common contract):
  `setMultiomics(result=)` and `setGiottoImage(image=)` are now `x` like every
  other setter, and `getPolygonInfo(polygon_name=)` is now `name`. The old
  names remain as deprecated aliases via `deprecate_param()` and continue to
  work with a warning. Positional calls are unaffected. Following the existing
  convention (`calculateOverlap(spatial_info)`, `getExpression(values)`), the
  aliases live on the methods only and reach them through the generic's
  `...`, so dispatch signatures are unchanged.
- `image_type` formal removed from `getGiottoImage()`, `setGiottoImage()`,
  `plotGiottoImage()`, and `distGiottoImage()`. The param had been
  deprecated for a long time and was a no-op in all four: the accessors
  never read it, `plotGiottoImage()` overwrote any supplied value by
  inspecting the class of the fetched image, and `distGiottoImage()`
  accepted only its default `"largeImage"`. Image class is determined from
  the object itself. Note this does not affect the `img_type` argument of
  `list_images()` / `list_images_names()`, which is a working filter and
  is retained.

# GiottoClass 0.5.1 (2026/05/14)

## changes
- deprecated `area()` in favor of `expanse()`
- `createExprObj()` no longer coerces to exotic matrix formats -- `expression_matrix_class` param is deprecated
  - backed matrices (`HDF5Array`, `dbMatrix`, `IterableMatrix`) must be pre-constructed and directly passed to be used.
- added superseded note to `createGiottoImage()` documentation
- `calculateOverlap()` and `overlapToMatrix()` param harmonization
- refactor of `saveGiotto()` and `loadGiotto()`
- code reorganization for `classes.R`

## new
- `aggregateFeatures()` giotto object wrapper function for running `calculateOverlap()` and `overlapToMatrix()`
- `overlapPointDT()` and `overlapIntensityDT()` classes to store overlaps relationships efficiently and help with aggregation pipeline
- `giottoBinPoints` class for efficient binned spatial points
- `rbind` method for `giottoPoints`
- `affine2d` class is now exported

## bug fixes
- `overlaps()` will now properly find image overlaps
- fix a naming bug when exporting images during save
- `SpatVector` -> `data.table` coercion no longer returns empty when it has no attributes

## enhancements
- `crop()` for `giottoLargeImage`/`giottoAffineImage` is now lazy by default — uses `terra::window()` instead of materializing a crop unless `write = TRUE` or a `filename` is given
- `giottoPoints` `plot()` gains a `sigma` param for Gaussian smoothing of rasterized density; `count = TRUE` (replaces `dens` param) is now the default
- image plotting rework -- more params exposed, better defaults


# GiottoClass 0.4.12 (2025/12/12)

## bug fixes
- `seuratToGiottoV5()`/`giottoToSeuratV5()` updated for `layer` param (replacing `slot`)

## enhancements
- automatic checking for `"count"` column in feature info

## new
- `misc` slot for storing unstructured data

## enhancements
- escape hatch for gobject initialize checking. Set option `"giotto.init_check_severity"` to `"stop"` (default), or `"warning"` depending on needs.

# GiottoClass 0.4.10 (2025/09/30)

## bug fixes
- fix bug in spatial grid getter [#1193](https://github.com/drieslab/Giotto/issues/1193) by RunBelief

## enhancements
- improvements to `tif_metadata()` and `to_simple_tif()`

# GiottoClass 0.4.9 (2025/07/07)

## bug fixes
- fix irregular default x padding/shift behavior [#1140](https://github.com/drieslab/Giotto/issues/1140) by rbutleriii

# GiottoClass 0.4.8 (2025/06/17)

## new
- `calculateLabelProportions()` for label proportions calculation from table, network neighbors, and polygon selections
- `clusterData()` generic for {bluster} integration

## changes
- `calculateSpatCellMetadataProportions()` now deprecated in favor of `calculateLabelProportions()`
- `spatValues()` 2nd arg has been changed to `feats`

# GiottoClass 0.4.7 (2025/05/06)

## new
- `spatIDs()<-` for `giottoPolygon`
- `combineGeom()` and `splitGeom()` for `giottoPolygon`
- `processData()` generic and `processParam` class
- `svkey` metaprogramming object for storing `spatValue()` parameters for later eval.

## bug fixes
- fixes and updates for {spatialdata} and {anndata} interoperability.
- fix bug introduced in 0.4.6 with `shear()` for `giottoPolygon`.
- fix {magick} `giottoAffineImage` realization when extent does not match the image dims ratio.
- fix `ext<-()` for `spatLocsObj`
- fix `ext<-()` for `giottoAffineImage`
- fix external affine matrix compatibility. `affine()` now has `pre_multiply` param to switch between working with affine matrices defined for either pre or post-multiply. Pre is the general convention, but Giotto internally uses post. This will be addressed in a later update.
- fix `giottoToSeuratV5()` selection of a default image to use
- replace internal usage of deprecated create_spat_net_obj -> createSpatNetObj and set_spatialNetwork -> setSpatialNetwork when calculating spatial networks.
- fix `createGiottoPolygon()` not preserving attributes from `data.table` inputs
- fix `loadGiotto()` error when a non-expected reticulate environment is already activated in the session
- fix `createGiottoLargeImage()` and `createGiottoPolygonsFromMask()` to align with {terra} `v1.8-21` `rast(noflip = TRUE)` [#1102](https://github.com/drieslab/Giotto/issues/1102) by StevenWijnen and rbutleriii
- add fallback for when attributes do not match number of geometries in `createGiottoPolygon()` so that poly_ID col is not dropped
- fix `calculateOverlap()`when raster aggregation finds polygons with no values
- fix `createGiottoPolygon()` dispatch on `character` so that it can access poly cleanup params
- fix incorrect `giottoInstructions` class in older objects now possible via `updateGiottoObject()`
- Remove imports on deprecated {terra} `convHull()`, `minRect()`, `minCircle()`, in favor of `hull()` usage [#1153](https://github.com/drieslab/Giotto/issues/1153) by demographix
- Remove import on {terra} `area()`, define as new generic from {GiottoClass}
- fix `loadGiotto()` issue when there are multiple polygons and some only some of them have created centroids [#304](https://github.com/drieslab/GiottoClass/issues/304)
- fix `joinGiottoObjects` polygon joins when there is more than one set of polygons [#305](https://github.com/drieslab/GiottoClass/issues/305)

## changes
- `remove_background_poly` now defaults to `TRUE` during polygon ingestion
- move {magick} from imports to suggests
- {terra} `>=v1.8-21`
- deprecate `spatQueryGiottoPolygons()` in favor of more general `spatQuery()`
- deprecate `ometif_metadata()` in favor of `tif_metadata()`
- deprecate `ometif_to_tif()` in favor of `to_simple_tif()`

## enhancements
- `[[` can now be used to select channels in `giottoLargeImage`-inheriting objects
- `XY()` replacement function for `SpatVector` now has `geomtype` param in case of `"none"` geometries
- `negate` param for negative selection in `sliceGiotto()`
- `spatUnit()` and `featType()` method for `giotto` to find existing spatial units and feature types
- expose `make_valid` param and `...` passing for `createGiottoPolygon()` `data.frame` method
- `createGiottoPolygon()` `part_col` param for generating multipolygons from `data.frame-like` inputs.
- `combineCellData()` `ext`, `xlim`, `ylim` cropping. (also background poly removal in case of cropping artefacts)
- large improvements to anndata and spatialdata converters (see [#294](https://github.com/drieslab/GiottoClass/pull/294))
- `spatLocsObj` can now be created from `numeric` xy pairs and xyz triplets
- improvements to `spatQuery()`
- add support for qptiff in `tif_metadata()` and `to_simple_tif()`
- `as.matrix()` for `nnNetObj()` [#262](https://github.com/drieslab/GiottoClass/issues/262)


# GiottoClass 0.4.6 (2025/01/17)

## bug fixes
- fix `gefToGiotto()` gene column reading [#255](https://github.com/drieslab/GiottoClass/pull/255) by cmubioinformatics
- fix `plot(add = TRUE)` for adding on to rasterized point plots
- fix `calculateOverlap()` when there are duplicate poly_IDs
- fix `calculateOverlap()` `giottoPolygon`, `giottoAffineImage` method. (The `giotto`, `missing` method still needs work)
- fix `calculateOverlap()` `giottoPolygon`, `giottoLargeImage` method that locked `name_overlap` to be `objName()` of `y`
- fix poly_ID generation when `terra::makeValid()` increases number of polys
- fix `giottoPoints`, `giottoPolygon` `as.data.table()` conversion when `row()` = 0

## new
- `names()` and `names<-()` for `giottoLargeImage` inheriting objects to name image layers

## enhancements
- `make_valid` param for `createGiottoPolygonsFromDfr()` and `createGiottoPolygonsFromGeoJSON()`


# GiottoClass 0.4.5 (2024/12/09)

## enhancements
- `spatUnit()<-` and `featType()<-` `list` methods
- `set_default_spat_unit()` and `set_default_feat_type()` now look for defaults when given `NA_character_` inputs as well.
- `update_giotto_params()` can now be turned off with `options("giotto.update_param" = FALSE)`

## bug fixes
- fix `giottoToSeuratV5()` Interoperability for Xenium Image
- fix `createGiottoPolygon()` when no attributes information is provided
- fix `createGiottoPolygonsFromGeoJSON()` reading from json GeometryCollection type inputs

# GiottoClass 0.4.4 (2024/11/14)

## bug fixes
- fix cell metadata desyncing after `joinGiottoObjects()`
- fix `readExprMatrix()` when IDs are numerical barcodes
- fix `giottoAffineImage` not being detected during `saveGiotto()` image export step.
- fix `giottoAffineImage` `reconnect()` method

## enhancements
- `saveGiotto()` now has `include_feat_coord` param. If `FALSE`, transcript coordinates will be dropped during saving, which will make the object much less memory intensive.
- `saveGiotto()` now has a `export_image` param. If `FALSE`, the image will not be re-exported during the save process. (They can still be reconnected)

# GiottoClass 0.4.2 (2024/10/30)

## bug fixes
- fix default method setting in `createNetwork()` for "delaunay" networks
- fix y spacing of `makePseudoVisium()`

## changes
- `makePseudoVisium()` `micron_scale` (multiplicative scalefactor to get micron 
  scaled values) supercedes `micron_size` which used the inverse.


# GiottoClass 0.4.1 (2024/10/28)

## new
- `buffer()` for `giottoPolygon`, `giottoPoints`, `spatLocsObj`. Default is to crop by voronoi borders with `settleGeom()`
- `settleGeom()` for `giottoPolygon` and `SpatVector` for finding non overlapping borders determined by voronoi


# GiottoClass 0.4.0 (2024/10/27)

## breaking changes
- stop exporting deprecated internal accessors
- terra requirement raised to 1.7.41 for `minCircle()`

## bug fixes
- fix `dimnames()` for some subobjects
- fix `joinGiottoObject()` for gobjects with only poly and point data [#233](https://github.com/drieslab/GiottoClass/issues/233)
- fix `joinGiottoObject()` for gobjects with image intensity overlaps features
- fix subsetting error due to expression `matrix` drop to `numeric` when only one cell is left
- `shift_vertical_step` and `shift_horizontal_step` args in `createGiottoPolygonsFromMask()` when numeric now shift by steps based on the dims of the image instead of just by the numerical value provided.
- fix feature metadata not being mixedsorted after join
- fix non-inclusive subsetting when not all minmax values are supplied to `subsetGiottoLocs()` 
- fix `giottoAffineImage` loading after being saved

## enhancements
- python packages to install through pip is now settable in `installGiottoEnvironment()` [#224](https://github.com/drieslab/GiottoClass/issues/224)
- `giotto` `initialize()` and slot checking behavior can be toggled now using `'giotto.init'` and `'giotto.check_valid'` options. [#946](https://github.com/drieslab/Giotto/issues/946) by rbutleriii
- `setGiotto()` now only initializes and performs checks once all items are added if a `list` input is provided.
- `instructions()` with no args will now call `createGiottoInstructions()`. You can also supply named args.
- `instructions(gobject, param)` and `instructions(gobject, param)<-` will now work for `giottoInstructions` objects for convenience.
- `[`, `[[`, `$`, `$<-`, and `subset()` for `giotto` see `?GiottoClass::subset_giotto`
- `subset` for `spatIDs()` and `featIDs()`
- `objName()`, `spatUnit()`, `featType()` generics now return `NA_character_` instead of erroring when used on unsupported classes.
- `ext()` and `ext<-()` can now be used to get and set extent of `affine2d`
- `rownames()`, `colnames()`, `dimnames()` for `giotto`
- `spatValues()` can get values from multiple spatial units.
- `createGiottoPolygonsFromMask()` now works with anything `terra::rast()` can read
- `createGiottoLargeImage()` now works with anything `terra::rast()` can read

## new
- `sliceGiotto()` for pulling out specific spatial units and feature types as independent `giotto` objects
- `splitGiotto()` for splitting a Giotto object into a list of Giotto objects based on a cell metadata column
- `as.list()` method for `giotto` to dump the data as a list of subobjects
- `XY()` and `XY<-()` for accessing and setting coordinate values of subobjects as `matrix`
- terra `convHull()`, `minRect()`, `minCircle()` for Giotto spatial vector classes
- `area()` for `SpatVector` and `giottoPolygon`


# GiottoClass 0.3.5 (2024/08/28)

## breaking changes
- `set_giotto_python_path()` will now also initialize python env to set by default and print which python env is active, but otherwise do nothing if any python env has already been initialized.
- deprecated `readGiottoInstructions()`, `showGiottoInstructions()`, `changeGiottoInstructions()`, `replaceGiottoInstructions()` in favor of `instructions()` generic

## bug fixes
- intensity images now automatically scale to estimated highest value
- `giottoPolygon` `plot()` default `max_poly` raised to `1e6`
- `giottoInstructions` no longer lose class when specific params are replaced
- `ometif_to_tif()` now checks for _imagecodecs_ package as well
- `anndataToGiotto()` and `giottoToAnndata` now check for _anndata_ package as well.
- fix `joinGiottoObjects()` `"z_stack"` join method
- fix error in documentation [#214](https://github.com/drieslab/GiottoClass/issues/214) by shaojunyu
- fix error in `installGiottoEnvironment()` [#1006](https://github.com/drieslab/Giotto/issues/1006) by 13954380607

## enhancements
- `print()` method for `giottoInstructions`
- `rbind()` for `spatLocsObj`


# GiottoClass 0.3.4 (2024/08/04)

## bug fixes
- hotfix anndata matrix support [#216](https://github.com/drieslab/GiottoClass/issues/216) by wwang-chcn

# GiottoClass 0.3.3 (2024/07/29)

## bug fixes
- fix flipping issue with `giottoAffineImage` for certain affine transforms

## enhancements
- `missing` method for `affine()` instantiates an `affine2d` object

# GiottoClass 0.3.2 (2024/07/26)

## breaking changes
- python environment installation and how it relates to default settings such as .condarc may have changed.
- `giottoImage` `name` slot now requires `character` and will not accept `NULL`

## bug fixes
- `loadGiotto()` no longer errors with similarly named spat_units or feat_types (e.g. "cell" and "new_cell" would previously throw an error)
- fix in `giottoToSpatialExperiment()`
- fix for `giottoToSeuratV5` for cosmx mini dataset [#989](https://github.com/drieslab/Giotto/issues/989) by guillermoturiel
- fix issue with prints in `createGiottoCosMxObject()` [#960](https://github.com/drieslab/Giotto/issues/960) by GBeattie

## enhancements
- `verbose` param for `createNearestNetwork()`
- `checkGiottoEnvironment()` in addition to full filepaths, also now supports name of environment or installation directory
- `installGiottoEnvironment()`, `removeGiottoEnvironment()` now have `conda` param for setting path to conda executable and `envname` param for specifying environment by name
- `installGiottoEnvironment()` now has `confirm` param for skipping path input checks
- `t()` for `giotto` now affects images as well.

## new
- `affine()` for `giottoPolygon`, `giottoPoints`, `spatLocsObj`, `giotto`
- `shear()` for `giottoPoints`, `giottoPolygon`, `spatLocsObj`, `affine2d`
- `affine2d` class for accumulating linear transforms to be used with `affine()`
- `initialize()`, `[`, `$`, `show()`, `plot()`, methods for `affine2d`
- `spin()`, `rescale`, `spatShift()`, `affine()`, `flip()`, `shear()` `t()` methods for `affine2d`
- `giottoAffineImage` class for just-in-time affine transformed images
- `initialize()`, method for `giottoLargeImage`
- `initialize()`, `ext()`, `crop()`, `rescale()`, `spatShift()`, `plot()`, methods for `giottoAffineImage`
- `rescale()` method for `giottoImage`
- `spin()`, `shear()`, `affine()`, `flip()`, `t()` methods for `giottoAffineImage` and `giottoLargeImage` (which converts to `giottoAffineImage`)
- `as()` conversion from `giottoLargeImage` to `giottoAffineImage`
- `.get_centroid_xy()` internal for getting numeric centroid xy values of any object that responds to `ext()`
- `.bound_poly()` internal for generating a dummy polygon from the extent of any object that responds to `ext()`
- `.aff_shift_2d()`, `.aff_shift_2d<-()`, `.aff_linear_2d`, `.aff_linear_2d()<-` internals for accessing and manipulating affine matrices


# GiottoClass 0.3.1 (2024/05/21)

## bug fixes
- allow passing of additional params with `setGiotto()` with `...`
- `spatShift()` can now perform z shifts when start `spatLocsObj` has no z information
- fix bug in `joinGiottoObjects()` after v0.3.0 where it looks for the now non-existent `@largeImages` slot
- fix bug in `.update_image_slot()` after v0.3.0 where a NULL `@largeImages` slot will result in an error
- fix bugs in `spatShift()` and `rescale()` methods for `giotto` when setting a default `spat_unit` and `feat_type`

## enhancements
- `joinGiottoObjects()` extent detection and xshift defaults now depend on `ext()` of the gobject instead of any images (when available)
- `joinGiottoObjects()` now has a `dry_run` param for previewing where datasets will be spatially located after the join

## new
- `as()` conversion from `giottoLargeImage` to `array`
- `as.matrix()` method for `spatLocsObj()`


# GiottoClass 0.3.0 (2024/05/13)

## breaking changes
- deprecation of `reconnect_image_object()`, `reconnect_giottoImage_MG()` and `reconnect_giottoLargeImage()` internals in favor of simpler `reconnect()` generic
- `giotto` `@largeImage` slot is removed. All images now exist in `@images` slot.
- backwards compatibility for S3 `spatialNetworkObj` removed
- Not finding a specific `spatialNetworkObj` with `getSpatialNetwork()` is now upgraded to an error instead of returning `NULL` to be in line with other accessors.
- backwards compatibility for bare `data.table` spatial coordinates information is removed

## bug fixes
- fix `plot()` params passing for `giottoPolygon` when `type = "centroid"`
- fix `ext()` output for `giottoImage`
- `spatShift()` and `rescale()` now also affect gobject attached images [#945](https://github.com/drieslab/Giotto/issues/945) by rbutleriii

## enhancements
- use faster `terra::rasterize()` and `terra::plot()` instead of `scattermore::scattermoreplot()` for `giottoPoints` `plot()` method
- `plot()` `giottoPoints` method now plots density when `dens = TRUE`
- `show_max` param in `density()` and `hist()` to plot the image object's `max_window` setting
- `.identify_background_range_polygons()` now finds any polygons larger than a threshold percentage than the overall extent of the `SpatVector` input.
- `ext()` can now be used with `giotto` objects [#945](https://github.com/drieslab/Giotto/issues/945) by rbutleriii
- `ext()<-` can now be used with `giottoImage`
- `as` conversion from `giottoLargeImage` to `giottoImage` (`giottoImage` is sampled)
- `crop()` works for `spatialNetworkObj`

## new
- new `spatValues()` to get specific values from a `giotto` object in `data.table` format
- new `ometif_to_tif` to convert between .ome.tif and .tif
- new `terra::density()` and `terra::hist()` wrappers for `giottoLargeImage`




# GiottoClass 0.2.3 (2024/03/12)

## bug fixes
- fix `saveGiotto` with `overwrite = TRUE` [#870](https://github.com/drieslab/Giotto/issues/870) by rbutlerii
- fix `plot()` method param passing for `giottoLargeImage`. Ensure access to terra params

## enhancements
- `createGiottoPoints` `data.frame` method can now select which columns to use with `x_colname`, `y_colname`, `feat_ID_colname` params
- `giotto` now responds to spatial manipulation generics: `t()`, `flip()`, `rescale()`, `spatShift()`, `spin()`
- `spatUnit()` and `featType()` are now vectorized
- internal `get_spatial_locations_list()` and `get_spatial_network_list()` accessors now accept ":all:" token to get all available, ignoring spat_unit


# GiottoClass 0.2.2 (2024/03/01)

## bug fixes
- fix `createGiottoPolygonsFromMask()` IDs being applied out of sync to mask values
- fix `createGiottoPolygon()` `character` method dispatch for `raster` inputs
- remove unused `fix_multipart` param in `createGiottoPolygonsFromMask()`
- fix `giottoPolygon` ID caching after `rbind()`

## enhancements
- `createGiottoPolygonsFromMask()` now has `ID_fmt` param for finer control of automatic `poly_ID` generation
- `.flip_spatvect()` internal for flipping `SpatVector` across arbitrary x and y vals


# GiottoClass 0.2.1 (2024/02/28)

## breaking changes
- `giotto` slot `versions` supercedes `OS_platform`. Used for tracking GiottoClass version.

## bug fixes
- fix `subsetGiotto` unused `on` argument
- fix `giotto` object saving when image intensities overlaps data are present.
- fix `exprObj` `show()` for small matrices
- fix `giotto` `calculateOverlap()` method when working with image intensities data.

## new
- `createNetwork()` hub function for creation of Giotto NN and spatial networks directly from matrices. Mainly for developers and advanced users.
- `edge_distances()` for calculating euclidean distances from numeric m x n `matrix` (nodes) and a `data.table` with *from* and *to* cols that define node connections.

## enhancements
- `addCellMetadata()` and `addFeatMetadata()` now support merging on the names of provided vector and factor data with metadata *cell_ID*/*feat_ID*.


# GiottoClass 0.1.3 (2024/01/12)

## bug fixes
- fix unexpected sorting in `addCellMetadata()` and `addFeatMetadata()` [#853](https://github.com/drieslab/Giotto/issues/853) by rbutleriii

## new
- `init_gobject` param in `loadGiotto()` to control whether object initialization is also performed after load
- vignette for image tools

## enhancements
- ID sorts now use `gtools::mixedsort()` [#853](https://github.com/drieslab/Giotto/issues/853) by rbutleriii
- more subobjects respond to `colnames`, `rownames`, `dimnames`
- `plot()` and `show()` now handle 3D `spatLocsObj`

# GiottoClass 0.1.2 (2024/01/02)

## Added
- Added: `max_window` and `colors` slots to `giottoLargeImage`. Use `GiottoClass:::.update_giotto_image()` to update outdated objects.
- Added: `.bitdepth()` internal function to detect image bitdepth from sampled values
- Added: re-export `getMonochromeColors()` from *GiottoUtils*
- Added: `giottoPolygon`, `giottoLargeImage` method for `calculateOverlap()`
- Added: vignette for working with spatial classes
- Added: `output` param to `.spatraster_sample_values()`. Can now return as sampled `data.frame`, `array`, `magick`, `EBImage`

## bug fixes
- param fixes in raster `calculateOverlap()` workflows


# GiottoClass 0.1.1 (2023/12/16)

## Breaking Changes
- Removed: `getRainbowColors()` to *GiottoUtils*
- Removed: `get_prev_fname()` and `get_args()` to *GiottoUtils* 
- Removed: `aggregateStacksPolygonsOLD()`

## Added
- Added: `.gstop()` for GiottoClass specific errors
- Added: `plot()` method for `dimObj`
- Added: `ncol()` and `nrow()` methods for `dimObj`
- Added: `dimObj` additional info now accessible using `$` and `$<-`
- Added: `spatEnrObj` cols now accessible using `$` and `$<-`
- Added: `evaluate_input()` as exported wrapper for `evaluate` functions
- Added: `as.polygons()` `data.frame` method for correctly formatted data.tables (replaces internal `dt_to_spatvector_polygon()`)
- Added: `as.polygons()` `data.frame` method for correctly formatted data.tables (replaces internal `dt_to_spatvector_points()`)
- Added: autocompletes for `$` with `spatLocsObj`, `spatEnrObj`, `dimObj`, `cellMetaObj`, `featMetaObj`, `giottoPolygon`, `giottoPoints`
- Added: `toplevel_params` param to `subsetGiottoLocs()`
- Added: `spin`, `spatShift`, `rescale` methods for `data.frame`

## Changes
- Fixed: Provenance now not accidentally created as a list in `addSpatialCentroidLocations()`
- Changed: `giottoPolygon` `plot()` now automatically switches to centroid plotting with more than 1e4 polys
- Changed: Package internal functions now have `.` prefix



# GiottoClass 0.1.0 (2023/11/29)

## Breaking Changes

- Giotto subsetting rework

## Added

- Added: `terraVectData` as virtual parent class for `giottoPolygon` and `giottoPoints` classes
- Added: `$` and `$<-` methods for `terraVectData`
- Added: `ext<-()` method for `giottoPolygon`, `giottoPoints`
- Added: `crop()` method for `giottoLargeImage`, `giottoPoints`
- Added: `[` subsetting for `giottoPoints` and `giottoPolygon` with numerical, logical, and character (by ID)
- Added: `as.sf()` and `as.stars()` converters for `giottoPoints` and `giottoPolygon`
- Added: `setGiotto()` generic
- Added: `gap` param to `tessellate()` which introduces a variable gap between the polygons tessellated
- Added: `triGrid()`
- Added: `orthoGrid()`
- Added:  DelayedMatrixStats to suggests
- Added: `calculateOverlap()` and `overlapToMatrix()` as generic functions for feature and image overlap aggregations

## Changes

- Improved: performance of gefToGiotto()
- Updated: `spatIDs()` and `featIDs()` methods for `giottoPolygon` and `giottoPoints` to allow returning non-unique IDs
- Added: check for `plot()` when `giottoPolygon` or `giottoPoints` objects contain no geometries
- Added: warning for `crop()` when `giottoLargeImage`, `giottoPolygon`, `giottoPoints` objects are being cropped with an extent that does not include any information
- Changed: Conversion of `createGiottoPoints()` to a generic function
- Deprecate: `radius` param in favor of `shape_size` for `tessellate()`
- Fixed: python `.install_github_link_pip()` param
- Fixed: python `create_AnnData()` added to `globals.R`



