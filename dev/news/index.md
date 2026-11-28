# Changelog

## GiottoClass 0.8.0

### python

- Python is no longer looked for or started when giotto objects are
  created or loaded, and no Giotto Python environment is needed. Python
  tools run in worker R sessions with their own environment
  ([`GiottoUtils::py_run()`](https://giotto-suite.github.io/GiottoUtils/reference/py_run.html),
  uv through `reticulate::py_require()`); `options(giotto.py_python =)`
  points them at an own Python.
  [`to_simple_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)
  and the tifffile fallback of
  [`tif_metadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tif_metadata.md)
  run this way. Loading also works without conda.
- [`installGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md),
  [`removeGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md),
  [`checkGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md),
  [`set_giotto_python_path()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  and
  [`checkPythonPackage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/checkPythonPackage.md)
  are deprecated.
  `createGiottoInstructions(python_path, no_python_warn)` and
  `loadGiotto(python_path)` only keep the path.
- The Python and package versions a tool ran with (`py_versions`,
  attached through
  [`update_giotto_params()`](https://giotto-suite.github.io/GiottoClass/dev/reference/update_giotto_params.md))
  are recorded in the step’s history record:
  [`objHistory()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objHistory.md)
  lists them and
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  keeps them.
- reticulate moves to Suggests. Requires GiottoUtils 0.2.11.

### breaking changes

- `gefToGiotto()` is removed: Giotto’s `importStereoSeq()` reads
  Stereo-seq GEF files. rhdf5 is no longer suggested.

- The Seurat, AnnData, SpatialData and Bento converters moved to
  GiottoConnect: `seuratToGiotto()`, `giottoToSeurat()`,
  `anndataToGiotto()`, `spatialdataToGiotto()` and `createBentoAdata()`
  are removed here, as are `seuratToGiottoV4/V5()` and
  `giottoToSeuratV4/V5()` (use GiottoConnect’s `seuratToGiotto()` /
  `giottoToSeurat()`). `giottoToAnnData()`,
  `giottoToSpatialExperiment()` and `spatialExperimentToGiotto()` are
  removed too: GiottoConnect’s versions write `.h5ad` without python and
  return one SpatialExperiment.

- `giottoToSpatialData()` is retired, with its python scripts `g2ad.py`
  and `g2sd.py`. Export to SpatialData will be revisited in
  GiottoConnect.

- [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md)
  reads matrices in the standard pre-multiply convention by default
  (`pre_multiply = TRUE`): `c(x', y', 1) = A %*% c(x, y, 1)`, where
  earlier versions applied the transposed linear block. Pass
  `pre_multiply = FALSE` for the old reading. `affine2d` stores its
  matrix in the same convention. Objects saved by earlier versions are
  converted on load and place their images and spaces exactly as before.

### changes

- `analyzeData(x, featStatsParam, groups =, stats =)` takes `"sum3"` and
  `"sum4"`, the per-feature sums of cubes and fourth powers, for higher
  moments such as the kurtosis in local Moran’s I variance. The default
  accumulators and their columns are unchanged.
- [`createGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_giotto.md),
  [`createGiottoObjectSubcellular()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_giotto.md)
  and
  [`readExprMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/readExprMatrix.md)
  set data.table threads to `cores` only while they run; they no longer
  change the session setting. Requires GiottoUtils 0.2.12.

## GiottoClass 0.7.31

### changes

- Python scripts no package loads any more are removed from
  `inst/python` (Leiden, Louvain, Scrublet, SpatialDE, silhouetteRank,
  the legacy HMRF readers and a duplicate of Giotto’s segmentation
  script); `g2ad.py`, `g2sd.py` and `tif_convert.py` remain.
- [`reconnect()`](https://giotto-suite.github.io/GiottoClass/dev/reference/reconnect.md)
  on an image opened from the file it was made from keeps the stored
  intensity range and integer flag instead of sampling the pixels again.
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  no longer reads each image at full resolution when its file has no
  usable overviews (2.2 s per image on Atera’s VRT images).

## GiottoClass 0.7.30

### bug fixes

- [`setSpatialGrid()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setSpatialGrid.md)
  takes the spatial unit, feature type and name from the grid object
  when they are not given.
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  failed on objects with a spatial grid (e.g. the starmap mini) with
  “attempt to select less than one element”.
- [`getMultiomics()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getMultiomics.md)
  names the missing result in its error (“object ‘result_to_use’ not
  found” before), and with `result_name = NULL` returns the first stored
  result.
  [`setMultiomics()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setMultiomics.md)
  notes when it replaces a result. Both looked the slot up with
  `feat_type` and `integration_method` swapped.
- [`subsetGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/subsetGiotto.md)
  drops multiomics results (e.g. from `runWNN()`) with a warning when it
  removes cells: they were kept unchanged, for every cell of the full
  object, and `runIntegratedUMAP()` then embedded the removed cells.
  [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
  lists them among the results it drops.

### changes

- Delaunay networks default to the `geometry` backend, which is much
  faster than `deldir`. On square grids the two can pick different
  diagonal edges; `method = "deldir"` (now in Suggests) reproduces
  earlier networks.

## GiottoClass 0.7.29

### changes

- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  returns the object invisibly; use `g <- saveGiotto(g)`. A backed
  object can change in the save, which also records the snapshot it now
  matches in `@versions$snapshot`.
- [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
  and
  [`createGiottoMulti()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoMulti.md)
  keep the snapshots their inputs were last loaded from or saved as, so
  the result’s first save names all of them as parents.

## GiottoClass 0.7.28

### new

- Methods can declare the paper to cite: a package defines
  [`methodCitation()`](https://giotto-suite.github.io/GiottoClass/dev/reference/methodCitation.md)
  for its param class. When the param is recorded with
  `update_giotto_params(attachments =)`, the citation is stored with the
  step and shown once per session (`options(giotto.cite = FALSE)` turns
  this off).
  [`objCitations()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objCitations.md)
  lists the citations of every step in an object’s history, also from a
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  folder.
  [`citeMethod()`](https://giotto-suite.github.io/GiottoClass/dev/reference/citeMethod.md)
  shows one citation for functions that do not return a giotto object.
- [`objUID()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objUID.md)
  returns the identifier a `giotto` object is given at creation, which
  stays with it through edits, copies, subsets, saves and loads. A
  `giottoMulti` now gets one of its own.

### changes

- `g[[..., drop = FALSE]]` and
  [`sliceGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/sliceGiotto.md)
  keep the object’s uid, backend, views, spaces, parameters and `@misc`.
  A disk-backed object used to come back in memory.

## GiottoClass 0.7.27

### new

- Bin points carry their geometry: `bin_width`, `bin_offset` (from a
  bin’s point to its centre) and `bin_overlap`, the rule
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  uses for them unless told otherwise.
  [`createGiottoBinPoints()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giottoBinPoints-class.md)
  takes all three; readers set them for their platform. Objects saved
  earlier get the defaults (`NA`, `c(0, 0)`, `"inside"`) from
  [`updateGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/updateGiottoObject.md).
- [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  on bin points takes `bin_overlap = "area"`: a bin goes to the one
  polygon holding its centre or, failing that, covering most of it, so
  every bin is counted once. `"inside"` (the bin’s point) stays the
  default. The rule is
  [`extract_bin_overlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/extract_bin_overlap.md);
  GiottoDisk applies it to store-backed bins.
- [`binOverlaps()`](https://giotto-suite.github.io/GiottoClass/dev/reference/binOverlaps.md)
  gives the polygon of each bin from a stored overlap, for in-memory and
  store-backed bin points alike.
- [`as.data.table()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.data.table.md)
  on bin points takes `bin_id = TRUE`.

### changes

- Polygon constructors repair invalid geometries (such as
  self-intersecting outlines) by default: `make_valid` now defaults to
  the `giotto.make_valid` option, `TRUE` when unset.
  `options(giotto.make_valid = FALSE)` turns it off for every reader.
  Valid geometries are left as they are, and only the invalid ones are
  checked and repaired.

## GiottoClass 0.7.26

### new

- [`createNearestNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNearestNetwork.md)
  records what it searched in the stored network’s `@misc$nn_input`: the
  reduction and its name, the dimensions actually used (or the
  expression values and features), `k`, and the engine, `ef` and
  distance. A step that reuses a stored graph, such as `runUMAP()`, can
  now check that it was built from the same input; the name `kNN.pca`
  alone says only that it came from some PCA. The kNN kept with an sNN
  carries the same record. See the “Recorded inputs” section of
  [`?createNearestNetwork`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNearestNetwork.md).

### bug fixes

- `createNearestNetwork(type = "sNN")` now passes `...` to the search
  behind the kNN it keeps (`keep_knn = TRUE`), as the other paths
  already did. Under `engine = "hnsw"`, `distance = "cosine"` used to be
  dropped there, so the kept kNN, and the sNN built from it, were
  searched with euclidean distance.

## GiottoClass 0.7.25

### new

- [`objManifest()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objManifest.md)
  and
  [`objHistory()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objHistory.md)
  also take a manifest or history already in hand, so it can be written
  (`file =`) or re-encoded (`output = "json"` / `"ndjson"`) without its
  object.

## GiottoClass 0.7.24

### new

- `objManifest(<path>)` and `objHistory(<path>)` also take a disk-backed
  project directory. It is detected as a source, and the snapshot is
  read through it (`name =`, the most recent by default).

## GiottoClass 0.7.23

### breaking changes

- `objManifest_json()` is removed. Use
  `objManifest(x, output = "json")`, or `objManifest(x, file = )` to
  write the file.
- [`objHistory()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objHistory.md)
  returns one record per step (`fn`, `params`, `status`, `error`,
  `diff`, …) instead of `@parameters`’ character vectors. It prints the
  same step view, now with the parameters as written (`1:30`) and the
  status of a failed step. `ghistory_records()` and
  `objHistory_ndjson()` are removed; use
  [`objHistory()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objHistory.md)
  and `objHistory(output = "ndjson")`.

### new

- [`objManifest()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objManifest.md)
  takes `output = "json"` and `file =`, and dispatches on `gAny`. A
  `giottoMulti` method is not written yet.
- `objManifest(<path>)` reads the manifest saved by
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  back, given the save folder or its `manifest.json`, without loading
  the object. It is the same as the live manifest at save time, so it
  can go to
  [`manifestDiff()`](https://giotto-suite.github.io/GiottoClass/dev/reference/manifestDiff.md).
- [`objHistory()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objHistory.md)
  is a generic on `gAny` with the same `output` and `file`, and
  `objHistory(<path>)` reads `history.ndjson` back from a save folder.

### changes

- Manifest JSON writes doubles with 17 significant digits and always
  with a decimal point, and keeps the finite values in an array numeric
  when others are `NA`, `NaN` or `Inf`, so a manifest reads back
  unchanged.

## GiottoClass 0.7.22

### new

- [`fingerprint_data()`](https://giotto-suite.github.io/GiottoClass/dev/reference/fingerprint_data.md)
  fingerprints BPCells and HDF5Array expression matrices from their
  handle: the delayed operations and the sizes of their backing files.
  The data is not read, and copying the files elsewhere keeps the
  fingerprint.

## GiottoClass 0.7.21

### new

- [`fingerprint_data()`](https://giotto-suite.github.io/GiottoClass/dev/reference/fingerprint_data.md)
  fingerprints functions by their code, so a payload holding one is no
  longer unfingerprinted. Values a closure captures are not seen.

### changes

- Manifests leave out CRS: polygon and point records drop `crs`, and
  image fingerprints no longer include it. Store-backed geometry no
  longer lists `crs` in `warnings`.

## GiottoClass 0.7.20

### breaking changes

- Manifest schema 0.2.0 replaces the unreleased 0.1.0. Each slot is a
  list of records, one per subobject, with its identity under `keys`:
  the arguments its getter takes. Metadata `columns` are keyed by column
  name.
- [`objManifest()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objManifest.md)
  drops `level` and `fingerprint`; every record is fingerprinted.
  Metadata level counts are opt-in with `levels = TRUE`.
- Manifest records no longer report sizes or extents (`shape`, `nnz`,
  `n_geom`, `extent`, …), which cost a scan on disk-backed objects. Cell
  and feature counts stay in the summary block.

### new

- [`fingerprint_data()`](https://giotto-suite.github.io/GiottoClass/dev/reference/fingerprint_data.md):
  the generic a payload representation, such as a disk-backed store,
  implements so manifests can fingerprint it.
- [`objManifest()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objManifest.md)
  reports the object’s backing source, and views and spaces.
- [`print()`](https://rdrr.io/r/base/print.html) on a manifest lists
  each slot’s records by their keys.

### changes

- Fingerprints hash in-memory content in full. Metadata is fingerprinted
  per column, so
  [`manifestDiff()`](https://giotto-suite.github.io/GiottoClass/dev/reference/manifestDiff.md)
  names the column an edit touched. Images are read at display
  resolution and keep their fingerprint through
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md).
- [`manifestDiff()`](https://giotto-suite.github.io/GiottoClass/dev/reference/manifestDiff.md)
  says “no detected change (N items unfingerprinted)” rather than “no
  state change” when it could not see into a record, and states a subset
  once instead of listing every record it touched.

### bug fixes

- Manifest JSON keeps list fields such as `provenance` as arrays; a
  single value was written as a bare string.
- Two subobjects with the same identity are both kept in a manifest and
  reported in `warnings`; one used to overwrite the other in a diff.

## GiottoClass 0.7.19

### bug fixes

- [`subsetGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/subsetGiotto.md)
  (and `filterGiotto()`, which calls it) no longer replaces the points
  of feature types it does not subset. Each one received the points of
  the feature type before it, so after the default `feat_type = "rna"`
  an object’s control-probe and codeword points were the `rna` points.
  Affects every object with more than one points feature type, in memory
  or disk-backed, since 0.5.1; re-run from before the subset to recover
  them.

## GiottoClass 0.7.18

### bug fixes

- A polygon set on a disk-backed object no longer keeps terra centroids
  next to its store. They did not survive a snapshot, so
  `filterGiotto()` and
  [`subsetGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/subsetGiotto.md)
  failed with “object ‘poly_ID’ not found” after
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md),
  for example with the cell outlines from a Stereo-seq reader. The
  centroids are derived from the store.

- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  errors when `foldername` is not a single folder name (it contains `/`
  or `\`, or is `.` or `..`) instead of creating the nested folders.
  Parent folders go in `dir`.

## GiottoClass 0.7.17

### changes

- [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  on a backend-managed project directory first upgrades the directory to
  the layout the installed backend reads (`sourceUpdate()`), so a
  project saved by an older backend version loads instead of being
  refused. Needs `GiottoDisk (>= 0.0.0.6)` for such directories.

## GiottoClass 0.7.16

### new

- [`spatialSmoothParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatialSmoothParam.md):
  [`processData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/processData.md)
  averages each cell’s values with its neighbours’ in a spatial network,
  counting edges in both directions. The giotto method writes the result
  as new expression values.
  [`spatial_smooth_operator()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatial_smooth_operator.md)
  returns the cells x cells matrix it applies, for backends that smooth
  themselves.
- [`featCorParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/featCorParam.md):
  [`analyzeData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/analyzeData.md)
  returns the feature x feature correlation, Pearson from moment sums or
  Spearman. With `smooth = spatialSmoothParam()` it correlates the
  smoothed values, which a backend can do without storing them.
  [`feat_cor_from_moments()`](https://giotto-suite.github.io/GiottoClass/dev/reference/feat_cor_from_moments.md)
  turns the sums into the correlation.
- [`createMetafeats()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createMetafeats.md)
  computes `"mean"` and `"sum"` scores for all modules in one product,
  so a disk-backed store is read once rather than once per module.
- `createMetafeats(stat = "zmean")` averages features after scaling each
  to mean 0 and standard deviation 1.

### bug fixes

- `createMetafeats(rescale_to =)` failed on a feature with the same
  value in every cell.
- [`compatible_spatial_network()`](https://giotto-suite.github.io/GiottoClass/dev/reference/compatible_spatial_network.md)
  checked only the `from` ends of the edges.

## GiottoClass 0.7.15

### changes

- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  and
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  use qs2 instead of qs, which is archived on CRAN and no longer builds:
  `method = "qs2"` writes `gobject.qs2`. The `"qs"` method is removed
  and `.qs` saves are no longer read. qs2 replaces qs in Suggests and in
  the CI workflow.

## GiottoClass 0.7.14

### new

- [`edgeStatsParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/edgeStatsParam.md)
  and an
  [`analyzeData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/analyzeData.md)
  method for matrices return the per-feature sums over a spatial network
  that Moran’s I, Geary’s C and join counts are computed from. With
  `groups =` the result also carries the per-group sums and
  group-to-group edge tables a null conditioned on a cell grouping
  (library-size bins, cell types) needs.

## GiottoClass 0.7.13

### changes

- `giottoBinPoints` can be store-backed, as `giottoPoints` and `exprObj`
  are: on a backed object `@spatial` holds a GiottoDisk points store and
  `@counts` a GiottoDisk expression store. Its methods hand such objects
  to GiottoDisk
  ([`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md),
  [`as.data.table()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.data.table.md),
  [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md),
  feature `[`), and
  [`setFeatureInfo()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setFeatureInfo.md)
  on a backed object writes in-memory bin points to the backend, as it
  does other feature info. `@counts` is typed `ANY`; in-memory bin
  points are unchanged.

## GiottoClass 0.7.12

### bug fixes

- [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  of polygons with `giottoBinPoints` indexes the bins’ counts directly
  instead of copying and joining the whole counts table. It also works
  where it failed: a bin inside two overlapping polygons (a data.table
  cartesian error), and bin points whose bins have no counts left, which
  put empty rows in the overlap and made
  [`overlapToMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/overlapToMatrix.md)
  fail.

## GiottoClass 0.7.11

### bug fixes

- [`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md)
  resolves `giottoBinPoints` as it does `giottoPoints` (space, then
  crops). A crop view, or any in-situ plot of a disk-backed object,
  holding bin points failed with “unable to find an inherited method for
  function ‘resolveRecipe’”.

## GiottoClass 0.7.10

### bug fixes

- [`overlapToMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/overlapToMatrix.md)
  and
  [`aggregateFeatures()`](https://giotto-suite.github.io/GiottoClass/dev/reference/aggregateFeatures.md)
  sum a points `count` column by default, as
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  already detects one. They counted overlap rows unless
  `feat_count_column = "count"` was passed, so points or
  `giottoBinPoints` carrying counts were undercounted.
  `feat_count_column = FALSE` still counts rows, and on store-backed
  points `calculateOverlap(feat_count_column = FALSE)` now reaches the
  store method.

## GiottoClass 0.7.9

### changes

- The `gAny` virtual class is exported. It is the base class that
  `giotto` and `giottoMulti` share, so another package can define one
  method on `gAny` and have it apply to both.

## GiottoClass 0.7.8

### bug fixes

- [`instructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_instructions.md),
  `instructions<-()`,
  [`activeSpatUnit()`](https://giotto-suite.github.io/GiottoClass/dev/reference/activeSpatUnit-generic.md)
  and
  [`activeFeatType()`](https://giotto-suite.github.io/GiottoClass/dev/reference/activeFeatType-generic.md)
  (and their setters) work on a `giottoMulti`. The multi always had an
  `@instructions` slot, but the methods were defined for `giotto` only,
  so anything that read plot settings from the object (`plotUMAP()`,
  `plotPCA()`, `dimFeatPlot2D()`, …) failed on a multi. The multi’s
  instructions are its own; the samples keep theirs. With no active
  spatial unit or feature type set, the default still comes from the
  mapping.
- [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  works on a `giottoMulti`. It forwards each subobject to its typed
  setter, and those already handled the multi, but
  [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  itself was defined for `giotto` only, so every analysis function that
  saves its result through it (`normalizeGiotto()`, `runPCA()`, …)
  failed on a multi. Expression, metadata, dimension reductions,
  nearest-neighbor networks, spatial enrichments and cross-sample
  spatial networks are written to the multi. Locations, polygons, points
  and images are refused with the same error as their typed setters,
  because each belongs to one sample.
- [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  with a list restores the `giotto.init` and `giotto.check_valid`
  options when one of the items fails. They were switched off for the
  loop and left off for the rest of the session.

## GiottoClass 0.7.7

### bug fixes

- [`svkey()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  takes `spat_enr_name` and forwards it. The class always had the slot,
  but the constructor didn’t accept the argument and `@get` never passed
  it on, so a key couldn’t point at a specific spatial enrichment.

## GiottoClass 0.7.6

### changes

- **`spatValues(svkey = )` takes a list of `svkey`s** and joins the
  results on `cell_ID`. Each key carries its own location, so one call
  can pull the same name from several places, such as `raw` and
  `normalized` expression, or a feature and a same-named metadata
  column. It’s a full join. A value name returned by more than one key
  is prefixed with the key’s list name, or, in an unnamed list, with its
  location (e.g. `raw_CD3E`). Keys must resolve to one `spat_unit`.
  `view`, `space` and `samples` apply to every key.

## GiottoClass 0.7.5

### changes

- **[`spatValues()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  gains `slot =`, mainly to scope the search to cell metadata** with
  `slot = "cell_metadata"`. Every other slot is already scoped by
  passing its name param (`expression_values`, `spat_enr_name`, …), but
  cell metadata has no name to pass. An unscoped search checks
  expression first, so a metadata column that shares a feature’s name
  returned the feature. `slot` also accepts the other slot names, which
  scope to that slot while leaving its item at the default. A `slot`
  that contradicts a name param is an error.
  [`svkey()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  takes and forwards `slot` too.
- **[`calculateMetaTable()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateMetaTable.md)
  computes its means in one grouped `analyzeData(featStatsParam)` call**
  instead of one pass per group, so a disk-backed expression store is
  read once rather than once per group. It reads the grouping columns
  with `spatValues(slot = "cell_metadata")`. The output is unchanged:
  same columns, same group and feature order, same values.

### bug fixes

- [`calculateMetaTable()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateMetaTable.md)
  with a single `selected_feats` entry no longer errors. The subset
  dropped the matrix to a vector.
- [`calculateMetaTable()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateMetaTable.md)
  names any `metadata_cols` missing from cell metadata.

## GiottoClass 0.7.4

### changes

- **`allMatrix`, `featStatsParam` and `cellStatsParam` are defined
  here**, moved down from Giotto together with the
  [`analyzeData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/analyzeData.md)
  methods for the two stats params. They are arithmetic summaries with
  no analysis choice in them, and packages that cannot depend on Giotto
  need them: per-group means for cluster heatmaps and trees, for
  example. `allMatrix` gains `DelayedArray` and BPCells’
  `IterableMatrix` at load time when those are installed, as it did in
  Giotto. Giotto’s `analyzeParam("feat_stats")` /
  `analyzeParam("cell_stats")` still build them. Construct them directly
  with `new("featStatsParam", param = list(...))`; `detection_threshold`
  defaults to `0`.

### bug fixes

- `analyzeData(<IterableMatrix>, featStatsParam)` with a
  `detection_threshold` above 0 no longer errors computing
  `mean_expr_det`. It clamped through the `allMatrix` threshold method,
  which assigns into the matrix and is not supported for BPCells
  matrices; it now calls `BPCells::min_scalar()`.

## GiottoClass 0.7.3

### bug fixes

- **A
  [`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md)
  op is scoped to one `spat_unit` and `feat_type`**, given by the new
  `spat_unit =` / `feat_type =` arguments and defaulting to the active
  ones. The surviving cell set is computed in that unit’s cell_ID
  vocabulary, and only subobjects in scope are narrowed; the rest are
  left untouched. Previously one set, computed in the active unit,
  narrowed every unit, so on an object whose units do not share IDs
  (cells and nuclei, say) every other unit came back empty. The getters
  resolve in the unit of the subobject they read, so
  `getSpatialLocations(g, spat_unit = "nucleus", view = )` narrows
  nuclei by their own coordinates.
  [`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md)
  is plumbing for consumers of one scope; to narrow a whole object, use
  [`subsetGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/subsetGiotto.md)
  or [`subset()`](https://rdrr.io/r/base/subset.html).
  - A filter step recorded against one `spat_unit` is an error when
    resolved for another. Filtering one unit by another’s values is not
    supported yet.
- A crop drawn in a named space now clips points and images in that
  frame. The region was applied to them as recorded, in whatever frame
  they were returned in, so a crop drawn in one space and read in
  another (or in the native frame) clipped the wrong area. The region is
  now projected from the step’s frame into the output frame first,
  through the new internal
  [`project_region()`](https://giotto-suite.github.io/GiottoClass/dev/reference/project_region.md).

### changes

- **[`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md)
  replaces
  [`materialize()`](https://giotto-suite.github.io/GiottoClass/dev/reference/materialize.md)
  and
  [`resolveSubobject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveSubobject.md)**,
  which were the same operation under two names, split at the point
  where one called the other. One generic now spans both levels of the
  walk: a container evaluates the recipe once and walks its slots, a
  subobject leaf applies the context it is handed. Dispatch is on
  `(x, coordinator)` and everything past `x` is passed by name —
  `resolveRecipe(g, view = "roi", space = "layout")`.
  - `materialize` was the wrong word, and an already-taken one: it is
    used elsewhere in the stack for pulling lazy or backed data into
    memory, which is the one thing this does not do — a resolved
    gobject’s subobjects are still whatever they were. “Resolve” was
    already the subsystem’s own verb, and the recipe is what it
    resolves. The name carries the noun because a bare `resolve()`
    collides with `future::resolve()`, which returns its input
    unchanged, so a script attaching future after Giotto would silently
    get an un-narrowed object.
  - **A leaf no longer takes the parent gobject.** It used it for
    exactly one thing, deriving the surviving cell_ID set, and that
    belongs at the container, which is the thing walking the nesting
    keys. A leaf now takes `keep`, `space` and `view`, so
    `resolveRecipe(myExprObj, co, keep = k)` is a unit test rather than
    a call needing a whole object graph. `keep` arrives as a promise, so
    a leaf that does not narrow by cell still never pays for it.
  - The per-leaf `.cache` lookup through `...` is gone with it: the
    value is computed once where it is known, which makes recomputation
    structurally impossible rather than merely avoided.
  - Removing the one use of a coordinator inside the space-application
    helper exposed that it had been threaded through the whole
    crop-carrier chain to reach it, and read nowhere else. Five internal
    helpers lose the argument.
  - **[`resolveKeep()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveKeep.md)
    is the seam a coordinator replaces.** It evaluates the view into the
    op’s surviving cell set and dispatches on the coordinator. The set
    travels as a `viewKeep`, an environment with one form per
    coordinator that reads it: `vector`, a character vector, for the
    in-memory one; a backed coordinator can add a lazy query. A
    coordinator that extends another fills in the inherited forms as
    well as its own, so a subobject that falls through to an inherited
    leaf finds the form that leaf reads, and the set is evaluated once.
    It is an environment so an inherited form can be installed with
    [`delayedAssign()`](https://rdrr.io/r/base/delayedAssign.html) and
    computed only if a leaf reads it.
  - **A leaf that clips geometry is handed `spaces =`**, the object’s
    `@spaces` list, and looks up a crop step’s recorded frame there
    instead of reaching back into the gobject.
  - [`resolveSubobject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveSubobject.md)’s
    five-slot dispatch signature is gone. Every registration used only
    `(subobj, coordinator)`; the middle three were always `ANY`.
  - **`prepareIds()` is removed**, not deprecated. It was an exported
    identity transform with no call sites in any package, and the two
    companion generics its design note promised — one to apply a
    prepared ID set, one to translate a predicate — were never written.
    All three dispatched on the coordinator, which is now what the leaf
    generic dispatches on, so each coordinator’s `resolveRecipe` methods
    do that work directly.
  - **Both old names keep working for one release.**
    [`resolveSubobject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveSubobject.md)
    forwards to
    [`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md),
    and the walk still routes through it for any coordinator that has
    not registered `resolveRecipe` methods yet — a coordinator
    registered outside this package has a release in which both names
    resolve before the alias is dropped. The routing test is whether a
    method is registered under the old name for that pair, not whether a
    `resolveRecipe` method exists — concrete coordinators inherit the
    in-memory one, so the latter is always true and would send backed
    data down the in-memory path without an error.

### docs

- `design_view_space.Rmd` gains the record for the
  [`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md)
  merge: why the name changed, why `view` left the dispatch signature,
  and why a leaf is handed its context instead of the gobject.
- [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  on a gobject without `view =` now points to reading through `view =`
  on a getter or plot function, not to
  [`resolveRecipe()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveRecipe.md),
  which is plumbing.

## GiottoClass 0.7.2

### bug fixes

- [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  on a `spatialNetworkObj` failed with igraph’s “Invalid vertex names”
  because it still indexed the coordinate columns the pre-0.6.0 edge
  table carried. A network stores edges between named cells and no
  geometry, so it now says that instead of guessing, and
  `plot(<spatialNetworkObj>, <spatLocsObj>)` draws it against the
  locations that supply the coordinates.

- `gpoly[ids]` and `subset(gpoly, cell_ids = )` errored with “argument
  is of length zero” on a `giottoPolygon` carrying overlaps, because the
  [`subset()`](https://rdrr.io/r/base/subset.html) method passes
  `feat_type = NULL` and the `":all:"` check did not allow for it. With
  no `feat_type`, a polygon subset keeps every overlap for the kept
  polygons, as `[` did before the method existed.

- A relative `save_dir` instruction is made absolute when it is set,
  through
  [`createGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_instructions.md)
  or `instructions<-()`. It was stored as given and resolved against the
  working directory at save time, so plots from a knitted document, a
  parallel worker or code after
  [`setwd()`](https://rdrr.io/r/base/getwd.html) could land in a
  different folder from the one named. Objects saved before this keep
  their relative `save_dir` until it is set again.

### changes

- **Breaking (gsource only):**
  [`getSpatialLocations()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getSpatialLocations.md)
  on a `giottoMulti` returns `sample::cell_ID` IDs, the vocabulary of
  joint cell metadata and expression, instead of each sample’s local
  IDs. The shape follows the space: in native frames or a
  `perSampleSpace` it is still a named list with one entry per sample,
  and a `combinedSpace` returns one `spatLocsObj` across its members
  (`samples =` narrows the members; naming a non-member is an error). A
  sample’s own locations, with local IDs, are
  `getSpatialLocations(mg[["a"]])`.
  [`spatValues()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  can now read `sdimx` / `sdimy` from a multi.

- `selectSamples()` is removed. A view’s sample step is recorded with
  `subset(mg, samples = , view = )`, which can record a filter in the
  same call, and `subset(mg, samples = )` without `view =` slices the
  multi. The spatial getters on a `giottoMulti` now honour a sample
  step: before, only
  [`materialize()`](https://giotto-suite.github.io/GiottoClass/dev/reference/materialize.md)
  did, so a view holding just a sample selection narrowed nothing when
  read through a getter. Sample names expand groups, several sample
  steps intersect, and an unknown name is an error.

- [`getCellMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getCellMetadata.md),
  [`getExpression()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getExpression.md)
  and
  [`getFeatureMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getFeatureMetadata.md)
  on a `giottoMulti` take `view =`, as they already did on a `giotto`.
  The view’s filter, crop and sample steps narrow the result whether it
  is assembled from the children or read from a joint slot; feature
  metadata passes through, since a view narrows cells. A view’s sample
  step now also bounds its cell set everywhere a view resolves, so joint
  dimension reductions and spatial enrichments read through `view =`
  narrow by it too.

- Downsampling an image for display – plotting a `giottoAffineImage`,
  coercing an image to `magick` or `EBImage`, and
  [`convertGiottoLargeImageToMG()`](https://giotto-suite.github.io/GiottoClass/dev/reference/convertGiottoLargeImageToMG.md)
  – now uses `terra::spatSample(method = "display")`, which reads from
  the image’s overviews when it has them. `method = "regular"` ignored
  them: on a 10x JPEG-2000 `.ome.tif` read through its VRT, one
  downsampled read of the whole image took ~2.2 s and now takes ~0.03 s.
  Displayed pixel values now come from the overview level, so they are
  averaged rather than exact.

- Creating or cropping a `giottoLargeImage` samples the intensity range
  the same way, so opening a 10x JPEG-2000 `.ome.tif` no longer spends
  ~2 s on it. The estimate comes from block-averaged overview pixels and
  so under-reports outliers, so `max_intensity` comes out lower than
  before on images that have overviews. `plot(<giottoLargeImage>)`
  derives its default display range from the bit depth of
  `max_intensity`, so such an image can plot brighter by default – on
  the Atera breast DAPI the range drops from 0-16383 to 0-4095. Image
  layers in the ggplot-based spatial plots do not use `max_intensity`
  and are unaffected. Images small enough for terra to know their exact
  range, and images without overviews, are unaffected.

- **`n_threads_build` is gone from
  [`hnswKNN()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hnswKNN.md),
  [`kNNNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/kNNNetworkParam-class.md),
  [`sNNNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/sNNNetworkParam-class.md)
  and
  [`createNearestNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNearestNetwork.md).**
  The HNSW index build now always runs on one thread, and that is no
  longer a choice. It was briefly an argument whose only non-default
  value was the wrong one: a parallel build races on insertion order,
  and no seed can pin it, because the interleaving is not drawn from an
  RNG. On a 169,528-cell Atera section, two runs of an otherwise
  identical script with a parallel build disagreed on how many cell
  types there were – 34 against 33, ARI 0.7998 – while the serial build
  gave bit-identical neighbour lists across five runs. Passing
  `n_threads_build` still works and now warns, rather than being
  absorbed by `...` in silence and leaving the caller believing they had
  enabled something. `n_threads`, which controls the read-only search,
  is unaffected and stays parallel.

- **`createNearestNetwork(type = "sNN")` now keeps the kNN it was
  derived from**, under `kNN.<dim_reduction_to_use>`, controlled by the
  new `keep_knn` argument (default `TRUE`). An sNN is a transform of a
  kNN and the kNN is the expensive half, but it was previously computed,
  used once and dropped — so nothing else could share it, and anything
  wanting the same neighbourhood (`runUMAP()`, in particular) had to
  repeat an identical search. The search now runs once and both networks
  are built from it, which is what makes an embedding and a partition
  rest on one graph rather than on two that happen to agree.
  `.net_dt_knn()` gained the `nn_network` short-circuit `.net_dt_snn()`
  already had, and the validation both use is now shared.

- **[`nnToUwot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/nnToUwot.md)**,
  converting a `kNN`/`NN` object from
  [`hnswKNN()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hnswKNN.md)
  or
  [`dbscan::kNN()`](https://michael.hahsler.net/dbscan/reference/kNN.html)
  into the `list(idx =, dist =)` that `uwot::umap()` and `uwot::umap2()`
  take as `nn_method`. Two conventions have to be reconciled and uwot
  validates neither, so getting either wrong corrupts the embedding
  silently instead of erroring: uwot names the matrix `idx` where a
  `kNN` object names it `id`, and uwot requires each observation to be
  its own first neighbour – it drops column 1 when fitting the local
  connectivity offset – where both search functions *remove*
  self-matches. Handing their output over unchanged discards every
  observation’s true nearest neighbour. The converter refuses input that
  already carries self, and refuses unsorted distances.

- **[`annotateSpatialNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/annotateSpatialNetwork.md)’s
  two annotations are now independent, and both are optional.** A
  network stores only edges, so anything about the cells an edge runs
  between is attached rather than read back — and attaching a label and
  attaching a position turn out to be one operation on two sources: take
  a cell-keyed value, write it onto each end of the edge.

  - `cluster_column` is optional (was required) and resolves through
    \[spatValues()\], so a label may come from cell metadata, an
    expression feature, an enrichment score or any other slot that
    function searches. It was read straight out of cell metadata before.
  - `coordinates` (default `TRUE`, as before) attaches `sdim[xyz]_begin`
    / `_end`, read live from the spatial locations so a transform
    already applied to them is carried along. `spat_loc_name` says which
    locations to read; previously the default set was always used, which
    could attach the wrong coordinates on an object holding more than
    one.
  - `...` passes through to
    [`spatValues()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md).
  - Callers that want labels and no geometry can now skip the merge —
    seven of the eleven in-suite call sites never read the coordinates.
    Callers that want geometry and no labels, chiefly plotting,
    previously had no way to ask at all.

- The coordinate join is an **inner** one, which is what narrowing means
  for a network: an edge whose endpoint is absent from the locations has
  no position and is dropped, so narrowing the locations narrows the
  edges to the induced subgraph. Nodes are not the network’s to supply —
  an edge table has no row for a cell with no edges — so a consumer
  takes its node set from the locations. Stated in `adr/0004` and the
  design article.

### docs

- `vignettes/articles/design.Rmd` arrives on this branch, and gains
  summary sections on multi-sample federation and on the view / space
  recipe layers.
- **Two new contributor articles**, `design_gmulti.Rmd` and
  `design_view_space.Rmd`, hold the design record for those two
  subsystems: what was decided, what was tried and removed, and what is
  deliberately left undone.
- The seven port-scaffolding documents in `vignettes/articles/` are
  retired. They were written to carry the gmulti / view-space port
  rather than to be read afterwards; the durable argument is in the
  three articles above, and status belongs to git.
- `vignettes/view_and_space.Rmd` is corrected where the subsystem moved
  underneath it: the recipe containers are classes holding plain steps,
  recording a space produces a `perSampleSpace` and a `combinedSpace` is
  declared, and a crop’s frame lives on its step.

## GiottoClass 0.7.1

### changes

- **View and space recipes carry their own name**, through the same
  `nameData` virtual class every other named subobject uses.
  `giottoView` had no name at all and `giottoSpace` declared the slot
  itself; both now inherit it, which is what puts recipes in the
  [`as.list()`](https://rdrr.io/r/base/list.html) /
  [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  loop instead of beside it.
- [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  accepts a `giottoView` or a `giottoSpace` and places it under the name
  it carries, the same way
  [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  places a `giottoImage`. A recipe with no name is refused rather than
  given an invented key — a frame keyed by something nothing resolves
  against is worse than an error. Name it with `objName(x) <-` or place
  it directly with `giottoView(x, "<name>") <-`.
- [`objName()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  / `objName<-()` work on both recipe kinds, inherited rather than
  written.
- `as.list(<giottoView>)` is now **name-keyed** —
  `list("<name>" = list(steps = ...))` — matching the space export and
  `@view` itself, so the export form states where a recipe belongs. The
  flat `list(steps = ...)` form a hand-written recipe takes is still
  accepted and arrives unnamed.
- Placing the same recipe under two keys now yields two recipes
  differing by name. The content round-trips unchanged; only the
  identity follows the key.
- **`+` composes any two recipes of a kind, and the result is always
  unnamed.** It previously refused two differently-named spaces, and on
  views it silently kept the left operand’s name. Both are gone:
  composition says how to *build* a recipe, never where it belongs.
  Carrying a name through would let `setGiotto(x, a + b)` overwrite `a`
  — a destructive result from an operator that reads as constructive,
  and silent, because the write succeeds. Deriving a name instead only
  moves the problem, since a deterministic derivation overwrites itself
  on a repeat and a random one litters the slot. Name the result where
  you place it: `giottoSpace(x, "<name>") <- a + b`. Composing is
  therefore safe to do freely; only placing can overwrite.

No migration is needed: `@view` and `@spaces` have never appeared in a
released version, so no stored object holds a recipe.

## GiottoClass 0.7.0

### new

- **View and space recipes** — named records of *what* a narrowing or a
  coordinate transform means, resolved on read rather than applied when
  recorded, so one object can carry several competing narrowings and
  frames at once. A view is a chain of `filter` / `crop` / `samples`
  steps; a space is a chain of transform steps keyed by sample.

- `giottoView` and `giottoSpace` classes. A view holds `@steps`; a space
  holds `@spaces`, a collection of named frames keyed by sample. A
  `crop` step records the `space` its region was read in, alongside
  `region`, `relation` and `geom` — so a step states its whole question,
  two views naming different frames compose, and one view may crop in
  more than one frame. Access with `[` (class-preserving, so the result
  is still editable) and `[[` (extracts the plain form); append with the
  builder verbs or `+`; export with
  [`as.list()`](https://rdrr.io/r/base/list.html). `sp[i, j]` resolves
  the sample — named key, else the shared default, else an empty step
  list — so a transform can be appended to a sample that does not exist
  yet. The steps themselves stay plain tagged lists, which is what keeps
  a recipe serializable.

- `giotto` gains `@view` and `@spaces` slots. Objects saved by an
  earlier version gain both on
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  /
  [`updateGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/updateGiottoObject.md).

- Recipes are built by **recording onto a name**, not by a constructor.
  [`subset()`](https://rdrr.io/r/base/subset.html) and
  [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  gain `view =` (with `samples =`,
  [`subset()`](https://rdrr.io/r/base/subset.html) records a sample step
  on a `giottoMulti` view), and the coordinate-frame verbs
  ([`spin()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spin.md),
  [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md),
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md),
  [`flip()`](https://giotto-suite.github.io/GiottoClass/dev/reference/flip.md),
  [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md))
  gain `space =`. The first call naming a recipe creates it; later calls
  with the same name append. Read them back with
  [`giottoView()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giottoView.md)
  /
  [`giottoViews()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giottoView.md)
  /
  [`giottoSpace()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giottoSpace.md)
  /
  [`giottoSpaces()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giottoSpace.md);
  the `<-` setters copy a recipe between objects or remove one, and
  validate what they are handed. A recorded recipe survives
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and reaches a
  parallel worker: the subset predicate is captured unevaluated and
  deparsed with its environment’s values substituted in, and a crop
  region normalizes to WKT. `negate = TRUE` is folded into the recorded
  predicate, so a step always states the question it will ask.

- `samples =` on the `giottoMulti` transform methods scopes a recorded
  transform to named children, which is how a cross-sample layout is
  built. Omitting it records against every sample the space already
  keys. A name that is not a child of the object is rejected when the
  step is recorded, rather than creating a chain nothing resolves
  against.

- [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  gains `relation =` — the spatial predicate a crop step evaluates
  (`intersects`, `disjoint`, `within`, `covered_by`, `touches`,
  `contains`, `covers`, `overlaps`, `crosses`) — and
  `geom = c("centroid", "poly")`, which declares what represents a cell
  when the predicate is evaluated. Centroids are the conventional
  approximation and remain the default; `geom = "poly"` tests the cell
  polygon itself, and a cell straddling the region boundary is kept or
  dropped accordingly. The four predicates that are always `FALSE`
  against a point (`contains`, `covers`, `overlaps`, `crosses`) warn and
  promote to `geom = "poly"`; the step records the *effective* value, so
  a serialized recipe always states what it will do.

- [`materialize()`](https://giotto-suite.github.io/GiottoClass/dev/reference/materialize.md)
  collapses a recipe into a real object: the recorded steps are applied
  and the result no longer carries the view or space.

- [`resolveSubobject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveSubobject.md)
  resolves one subobject through an active view and space, so getters
  return recipe-consistent content. The getters and the transform
  generics thread `view =` / `space =` through to it.

- [`spatRelate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatRelate.md)
  gains `SpatVector`, `character` (WKT), and `sf` methods on its `y`
  side, so a `giottoSpatial` `x` can be narrowed against any of them
  while keeping its carrier class. The `(giottoSpatial, SpatVector)`
  method delegates to whoever owns the geometry, so a disk-backed
  `@spatVector` dispatches to its own method and brings its own engines.
  `engine =` is validated rather than silently ignored: in memory only
  `NULL` / `"auto"` / `"terra"` are honoured, and naming a SQL engine
  fails instead of quietly returning a terra answer.

- [`spatRelate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatRelate.md)
  on points narrows by bounding box before calling terra, and answers
  exactly from the bounding box alone when the region is an axis-aligned
  rectangle. `disjoint` is computed as the complement of `intersects`,
  which is both exact and the cheaper of the two.

- `giottoMulti` class — container federating several `giotto` objects
  into one analysable unit. Spatial information stays per-child;
  non-spatial content is shared at the parent. Constructed with
  [`createGiottoMulti()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoMulti.md).

- `gAny` virtual class — dispatch tag shared by `giotto` and
  `giottoMulti`, so shared-domain methods can be written once.
  `giottoMulti` deliberately does not inherit from `giotto`, so a
  spatial method with no `giottoMulti` signature fails loudly rather
  than reading an absent slot.

- [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  and
  [`featIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  gain `giottoMulti` methods, returning globally namespaced
  (`sample::id`) IDs from the parent’s identity registry. `local = TRUE`
  returns child-level IDs and `object =` restricts to named children.

- [`subset()`](https://rdrr.io/r/base/subset.html) method for
  `giottoMulti` narrows the joint analysis view to a set of global cell
  and/or feature IDs. Narrowing is recorded on `@cell_ID` / `@feat_ID`
  and applied when shared-domain getters read a joint slot; the identity
  registry and the children themselves are left untouched, so the
  un-subset object remains the widen-back handle. A change to the child
  population resets any recorded narrowing.

- [`gmultiMapping()`](https://giotto-suite.github.io/GiottoClass/dev/reference/gmultiMapping.md)
  / `gmultiMapping<-` — the `giottoMulti` federation declaration. Three
  axes (`spat_unit`, `feat_type`, and `values` for expression names)
  each map gmulti-level handles to per-sample child-level names. Every
  entry keys every sample, with `NA_character_` as the deliberate-skip
  sentinel; a keyed sample whose child cannot satisfy the entry errors
  loudly at read time, naming the sample and the remedies. Mapping edits
  invalidate joint content per affected universe, and expanding a
  handle’s participation is blocked once its universe holds materialized
  joint content — drop the content, then re-declare.

- [`gmultiGroup()`](https://giotto-suite.github.io/GiottoClass/dev/reference/gmultiGroup.md)
  / `gmultiGroup<-` /
  [`gmultiGroups()`](https://giotto-suite.github.io/GiottoClass/dev/reference/gmultiGroup.md)
  and the `@groups` slot — register a name that refers to several
  samples at once. A group name is usable anywhere a sample name is
  (`samples =`, `object =`, every getter), so registering one adds no
  parameter to any signature. Groups may name other groups and resolve
  recursively, deduplicated in first-appearance order. A group and a
  child may not share a name; the clash is rejected at registration from
  whichever side arrives second. Membership is resolved when a group is
  *used*, so a group tracks the current child population — except on
  `@spaces`, which keys step chains by sample and therefore expands at
  record time. `@groups` is deliberately not pruned when a child is
  removed; a group naming a departed child errors at use, naming both.

- A `giottoMulti`’s default `spat_unit` / `feat_type` is now
  **combined** across children rather than taken from the first declared
  handle, which was the first child’s. `@mapping` unions every child’s
  handles, so the axis map is not a set of synonyms: the default is a
  handle every current child participates in, or the sole declared
  handle, and children that genuinely disagree are an error naming the
  handles and who carries each. Previously a heterogeneous federation
  silently routed every sample to the first child’s convention. Naming a
  handle explicitly is unaffected.

- Shared-domain getters (`getExpression`, `getCellMetadata`,
  `getFeatureMetadata`) gain `giottoMulti` methods: the joint slot is
  read when populated, otherwise content is assembled from children per
  the mapping, with `sample::id` global IDs. New args: `samples =`
  slices to named samples (also reachable as a `"sample::name"` prefix
  on `name =`), and `on_missing = c("error", "drop", "fill")` governs
  children that cannot contribute and mismatched feature panels /
  metadata columns — silent partial federations are gone. Assembled
  objects carry the federation handles on their identity tags
  (`spat_unit`, `feat_type`, `name`, `provenance`) and, for expression,
  a participation stamp on `@misc`.

- Spatial-domain accessors (`get/setSpatialLocations`,
  `get/setSpatialNetwork`, `get/setPolygonInfo`, `get/setFeatureInfo`,
  `get/setGiottoImage`) gain `giottoMulti` dispatch. **Getters resolve
  parent-first**: multi-level content when the slot holds what was asked
  for, otherwise a named per-child list, scoped by `samples =`, with any
  active narrowing applied either way. Passing `samples =` is an
  explicit request for per-child content and skips the parent level.

- **Breaking: `giottoMulti` setters write at the multi level only.** The
  `object =` write target is removed from all five, along with any way
  to reach a child through a setter — passing `object =` or `samples =`
  is refused by name rather than ignored. A `giottoMulti` is for
  combined analysis, whose artifacts are single items pulled from the
  parent; a per-child write would put a select-sample output in the same
  slot namespace as an all-sample one with nothing recording which is
  which. To change one sample, edit that child and put it back:
  `mg[["<sample>"]] <- <child>`.

- `@spatial_network` is the **only** multi-level spatial slot, and the
  test is whether the artifact can be decomposed into per-sample pieces:
  a cross-sample edge cannot, while a location, polygon, point or image
  each belong to exactly one sample. So
  [`setSpatialLocations()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setSpatialLocations.md),
  [`setPolygonInfo()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setPolygonInfo.md),
  [`setFeatureInfo()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setFeatureInfo.md)
  and
  [`setGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiottoImage.md)
  on a `giottoMulti` refuse and point at the child. Holding per-sample
  content at the parent would make its owning sample a `sample::` prefix
  on a string rather than where the thing lives.

- `giottoMulti` container surface: `as(g, "giottoMulti")`, `mg[i]` child
  selection (joint slots and mapping pruned to survivors),
  `mg[[name]] <-` child add/replace with mapping auto-seeding for the
  new sample, `names(mg) <-` rename (rewrites `sample::id` keys across
  joint slots and the mapping), and a
  [`show()`](https://giotto-suite.github.io/GiottoClass/dev/reference/show.md)
  method summarizing children, narrowing state, joint slots, and the
  mapping.

- [`combineMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineMetadata.md)
  and
  [`combineCellData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineCellData.md)
  accept a `giottoMulti`, returning named per-sample tables with
  joint-only metadata columns merged in through the access layer.

- `annotateGiotto(replace = FALSE)` merges into an existing annotation
  column instead of replacing it: a row the new mapping resolves is
  overwritten, a row it yields `NA` for keeps what it had. Annotation
  can then be refined in passes rather than rebuilt in one vector.

- [`addCellMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addCellMetadata.md)
  and
  [`addFeatMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addFeatMetadata.md)
  refuse positional input on a `giottoMulti`. The case this is for is a
  value computed through a view or from a subset of samples and then
  written back: it describes a narrower population than the joint
  metadata it lands in, so its row position lines up with nothing, and
  the lengths can still agree — which is what made the misalignment
  silent. Name it with cell / feature IDs, or pass a table carrying the
  ID column, and the existing key-based merge aligns it. **Any caller
  that hands one of these a bare vector now fails loudly on a multi**
  rather than mis-assigning; this is deliberate, and such callers should
  carry their IDs. A plain `giotto` is unchanged and keeps the
  positional fallback with its warning.

### bug fixes

- **[`materialize()`](https://giotto-suite.github.io/GiottoClass/dev/reference/materialize.md)
  accepts `view = NULL`.** `view` and `space` are independent knobs, but
  the generic only dispatched on `view = "character"`, so asking for a
  frame without also naming a view failed on dispatch. Everything below
  the dispatch already read a NULL view as “no narrowing”, so this lets
  an existing request through rather than adding a code path.
- **The `combine*` family no longer swallows `view` / `space` on a
  `giottoMulti`.**
  [`combineCellData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineCellData.md)
  declared both and forwarded neither to its per-child loop, so a view
  or frame named on a multi was silently ignored — the wrong cells, or
  the native frame, returned without an error to notice. These functions
  are the layer plotting reads through, so the result was a plot quietly
  drawn on the wrong data. Both now resolve at the parent before the
  loop, which is the only place they can resolve: a view is keyed by
  `sample::id` against joint metadata, and a `space` is a name the
  parent owns that a child cannot look up.
- [`combineMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineMetadata.md)
  gained `view` / `space`. It had neither, and is the function the
  majority of plotting paths call.
- **[`combineFeatureOverlapData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineFeatureOverlapData.md)
  reads a disk-backed points carrier.** It reached for
  [`.spatvector_to_dt()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dot-spatvector_to_dt.md)
  directly, which is only the in-memory half of
  [`as.data.table()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.data.table.md),
  so it was the single site in the combine family that opted out of the
  coercion seam — and the only thing standing between a backed object
  and `spatInSituPlotPoints()`. It now converts through
  `as.data.table(pts, geom = "XY")` and filters afterwards, since `$`
  and logical `[` are carrier-specific spellings while a `data.table`
  filter is not. **Output change:** the returned table no longer carries
  terra’s `geom` / `part` / `hole` bookkeeping columns, which nothing
  consumed; what remains is the shape
  [`combineFeatureData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineFeatureData.md)
  already returned, so the two branches of `spatInSituPlotPoints()` now
  agree.
- **A `combinedSpace`’s membership is now closed in practice, not just
  in documentation.** An unscoped (“broadcast”) step recorded onto one
  is expanded to its members at record time, so a sample outside the
  layout is no longer transformed as if it were in it. The member names
  are written into the step, so the recipe states its own scope and
  [`as.list()`](https://rdrr.io/r/base/list.html) round-trips it.
  Recording an unscoped step onto a `combinedSpace` with no members is
  an error — it would reach nobody. A `perSampleSpace` is unchanged: its
  membership is open, and a broadcast reaching a sample that appears
  nowhere in the recipe is what it means.
- **Recording a transform onto an unused space name now creates a
  `perSampleSpace`**, not a `combinedSpace`. A `combinedSpace` is
  declaration-only:
  `giottoSpace(mg, "atlas") <- combinedSpace(c("a", "b"))`. The kind
  decides job size, and only the per-sample size round-trips — it writes
  one artifact per child, which is the shape reading per child hands
  back, whereas a combined job writes one artifact at the parent and
  there is nowhere to put per-sample content back there. `samples =`
  does not decide the kind either way: scoping says which samples move,
  not whether they interact.
- **The `":default:"` space sentinel is removed.** The native frame —
  the one the data is already in — has no name: `space = NULL` is it. A
  sentinel was a second spelling of a value R already has, and since a
  transform recorded onto the native frame would stop it being native,
  the name could only ever stand for an empty recipe.
  `giottoSpace(g, ":default:")` now reports an unregistered space like
  any other unknown name.
- **A `combinedSpace` now builds one spatial network spanning its
  samples**, written to the `giottoMulti`’s `@spatial_network` with the
  children left untouched, instead of N independent per-sample networks
  in a shared frame. Cross-sample edges — the reason a combined frame
  exists — were never built before. A `perSampleSpace` still builds one
  network per child.
- [`createSpatialKNNnetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialKNNnetwork.md)
  and
  [`createSpatialDelaunayNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialDelaunayNetwork.md)
  no longer fail with `incorrect number of dimensions` on a
  `giottoMulti`.
- **All three network entry points now record the coordinate frame in
  the default name.**
  [`createSpatialKNNnetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialKNNnetwork.md)
  and
  [`createSpatialDelaunayNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialDelaunayNetwork.md)
  applied a frame without naming for it, so a framed build silently
  overwrote the native one under the same key. A framed build is now
  `scaled2x_knn_network` beside `knn_network`. Default names are
  otherwise unchanged.
- [`createSpatialNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialNetwork.md)
  on a `giottoMulti` dropped `space =` on the way to each child, so a
  per-sample frame build ran in the native frame. Each child is now
  handed the frame narrowed to itself.
- [`createSpatialKNNnetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialKNNnetwork.md)
  and
  [`createSpatialDelaunayNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialDelaunayNetwork.md)
  gain `default_name =`, the fallback used when `name` is `NULL` before
  the frame prefix is applied. Their `name` defaults change from a
  literal to `NULL`; the resulting default names are unchanged.
- **`view =` on a `giottoMulti` is evaluated at the parent and nowhere
  else.** The spatial getters forwarded the view *name* to each child,
  which looked it up in its own empty `@view` and failed with
  `no view named`. A view resolves once on the multi — filters read
  joint metadata, crops read fused coordinates, both keyed by
  `sample::id` — to one global allow-list that narrows every child’s
  output. Content with no cell axis (points, images) is cropped
  geometrically at the parent, on content the child already returned in
  the frame. A standalone `giotto` still resolves its own view
  unchanged.
- `space =` on a `giottoMulti` getter resolved the frame name against
  each *child*, whose `@spaces` is empty, so reading in a frame the
  multi plainly had failed with `'<name>' is not a registered space`.
  The four spatial getters that take a frame now resolve it once on the
  multi and hand each child the frame narrowed to itself. A public
  `space =` takes a registered name, never a `giottoSpace` handle: an
  object must own the frames it works in, or an artifact built in one
  records a frame name that resolves against nothing. Register a
  detached space first with `giottoSpace(x, "<name>") <- sp`.
- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  now refuses an in-memory `giottoMulti` with a message saying why,
  rather than failing on a missing slot. A multi needs a per-child terra
  export pass and a loader that agrees on the layout; a multi with a
  `@source` is unaffected and still goes to
  `GiottoDisk::snapshotSave()`. See
  [\#407](https://github.com/giotto-suite/Giotto/issues/407).
- Narrowing a `giottoPolygon` or `giottoPoints` left `@unique_ID_cache`
  holding the pre-narrowing IDs, so
  [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  /
  [`featIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  reported IDs the geometry no longer contained. Reachable through
  [`getPolygonInfo()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getPolygonInfo.md)
  and
  [`getFeatureInfo()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getFeatureInfo.md)
  on a narrowed `giottoMulti`, and through
  [`resolveSubobject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/resolveSubobject.md)
  under an active view.
- [`relate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/relate.md)
  on a `spatLocsObj` `x` errored with
  `x = "data.table", y = "SpatVector"`. The
  [`as.points()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.points.md)
  coercion was overwritten one line later, and the `y` branch guarded on
  `x`.
- [`annotateGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/annotateGiotto.md)
  no longer aborts when a cluster value has no annotation. An `NA` in
  the cluster column is a cell the clustering never placed rather than a
  cluster without an annotation, which is normal wherever the metadata
  population is wider than the analysis pool. Unmapped cluster values
  and unused `annotation_vector` keys are now both reported and the
  affected rows become `NA`, where an unmapped value previously
  interrupted the call. The mapping is also a single vectorized lookup
  rather than a per-row walk.

## GiottoClass 0.6.0

### new

- [`radiusNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/radiusNetworkParam-class.md)
  builds a fixed-radius spatial network: every pair of nodes within
  `eps` is joined, so degree follows local density rather than being
  fixed as it is for kNN. Backed by the exact
  [`dbscan::frNN`](https://michael.hahsler.net/dbscan/reference/frNN.html).
  `minimum_k` keeps a floor of nearest neighbours for nodes whose radius
  is empty, which otherwise drop out of the network entirely. Previously
  the only route to a distance-based network was kNN with a large `k`
  plus a `maximum_distance` filter, which reproduces the same graph but
  only once `k` reaches the largest neighbour count within the radius –
  below that it truncates silently, and the `k` needed is not knowable
  without computing it.
- `createSpatialNetwork(method = "radius", radius = )` reaches
  [`radiusNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/radiusNetworkParam-class.md)
  from the spatial wrapper, which previously offered only `"Delaunay"`
  and `"kNN"`.
- [`objManifest()`](https://giotto-suite.github.io/GiottoClass/dev/reference/objManifest.md)
  returns a machine-readable inventory of a `giotto` object: identity, a
  summary block, and a slot-by-slot description nested as the object
  nests it. Derived on demand, so it cannot go stale. `level = "full"`
  adds content fingerprints. `objManifest_json()` serializes it against
  the schema in `inst/schema/giotto-manifest-0.1.0.json`.
- [`manifestDiff()`](https://giotto-suite.github.io/GiottoClass/dev/reference/manifestDiff.md)
  compares two manifests and reports what changed, as data and as one
  sentence. Pure: manifests in, diff out. Use `level = "full"` on both
  sides to see a step that overwrote content in place: re-running a
  clustering or a normalization leaves every shape and name identical,
  so only the fingerprints move.
- `@parameters` entries now carry a structured record (`step_id`, `fn`,
  `params`, `timestamp`, `seed`, `status`, `diff`) as an attribute; the
  character entry every existing reader expects is unchanged. `params`
  holds the deparsed argument expressions, so `1:30` is no longer
  recorded as `1`. Read them with `ghistory_records()` or
  `objHistory_ndjson()`.
- [`recordGiottoStep()`](https://giotto-suite.github.io/GiottoClass/dev/reference/recordGiottoStep.md)
  logs a failed call or a change made outside a logging function
  (`status = "error"` / `"unattributed"`).
- `giotto` objects carry a `uid` in `@versions`, minted at creation and
  kept through copies and save/load.
- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  writes `manifest.json` and `history.ndjson` beside the saved object.
  Requires (Suggests); skipped when absent.
- [`hnswKNN()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hnswKNN.md)
  restored to GiottoClass, so `createNearestNetwork(engine = "hnsw")`
  works again. It had errored with
  `'hnswKNN' is not an exported object from 'namespace:GiottoDisk'`
  since 2026-08-11, when {GiottoDisk} removed the function intending to
  move it here and the move did not land, leaving `.nn_search()` calling
  a function that existed in neither package. Requires (Suggests);
  `engine = "dbscan"` remains the default and is unchanged.
- `ef` and `n_threads_build` are now exposed on
  [`kNNNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/kNNNetworkParam-class.md),
  [`sNNNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/sNNNetworkParam-class.md)
  and
  [`createNearestNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNearestNetwork.md)
  rather than only reachable through `...`. Both apply to
  `engine = "hnsw"` and are ignored by `"dbscan"`, so engines can be
  swapped without changing the call.
  - `ef` (default `200`, was `50`) is the recall/speed dial. Measured on
    a 158,662-cell Xenium sample at `k = 30`: `ef = 50` reproduced
    99.225% of the exact network’s undirected edges, `ef = 200`
    reproduced 99.995%, for 2.30s against 2.83s.
  - The index build is always single-threaded and this is not
    adjustable. Only the build is nondeterministic – concurrent
    insertion makes the graph depend on thread interleaving, while the
    search is read-only and deterministic at any thread count, so
    `n_threads` stays parallel. Costs 2.82s -\> 11.8s, still 6.8x faster
    than the 79.85s exact
    [`dbscan::kNN()`](https://michael.hahsler.net/dbscan/reference/kNN.html),
    with accuracy unchanged (recall 0.999980).
  - An `engine = "auto"` that selects by dataset size is planned; for
    now prefer `"dbscan"` on small data, where it is both exact and
    faster.
- `giotto` class gains a `source` slot for attaching a
  `gsource`-inheriting backend manager (see {GiottoDisk}).
- [`createGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_giotto.md)
  gains a `backend` param: accepts a filepath or a `gsource` object.
  - filepath is converted to a `GiottoDisk::gDirSource` automatically.
  - if `backend = NULL` – the usual in-memory path is used.
- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  and
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  now delegate to `GiottoDisk::snapshotSave()` /
  `GiottoDisk::snapshotLoad()` when a `gsource` backend is attached to
  the object. `foldername` and `dir` params are ignored in that case.
- On-disk persistence via `GiottoDisk::sourceWrite()` is now triggered
  inside `set_expression_values()`, `set_polygon_info()`, and
  `set_feature_info()` when a `gsource` backend is present.
- [`createNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNetwork.md)
  is now an S4 generic with method dispatch on `matrix`, `spatLocsObj`,
  `dimObj`, and `giotto` inputs.
- `networkParam` virtual class with concrete constructors
  [`kNNNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/kNNNetworkParam-class.md),
  [`sNNNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/sNNNetworkParam-class.md),
  and
  [`delaunayNetworkParam()`](https://giotto-suite.github.io/GiottoClass/dev/reference/delaunayNetworkParam-class.md)
  configure
  [`createNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNetwork.md)
  calls. The legacy `type` string arg is superseded by passing a
  `*NetworkParam` object.
- [`spatRelate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatRelate.md)
  generic — filter-form complement to
  [`relate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/relate.md):
  returns `x` narrowed by a spatial predicate rather than a relation
  matrix. Eager method on `(giottoSpatial, giottoSpatial)` wraps
  `relate() + subset`; the on-disk lazy form lives in GiottoDisk via
  methods on `parquetGeomBase`.
- [`as.igraph()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.igraph.md)
  works on `spatialNetworkObj` and `nnNetObj`, registered on {igraph}’s
  generic. `@network` holds the graph directly, so this is an accessor
  rather than a construction and returns the slot unchanged. When the
  slot is backed, the contents are handed to
  [`as.igraph()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.igraph.md)
  again and dispatch finds the backend’s own method – {GiottoDisk}
  registers one for `parquetEdgeStore`. This is how a backed network
  should be read from here, rather than by naming a package GiottoClass
  only Suggests.

### performance

- [`edge_distances()`](https://giotto-suite.github.io/GiottoClass/dev/reference/edge_distances.md)
  is vectorized. It called
  [`stats::dist()`](https://rdrr.io/r/stats/dist.html) once per edge,
  through a `2 x d x E` array built with an extra
  [`aperm()`](https://rdrr.io/r/base/aperm.html) copy; it now makes one
  pass over the endpoint rows. Measured 556x faster at 600,000 edges.
  All network backends funnel through it, so this is what dominated once
  a fast triangulation was in use: Delaunay via `geometry` at 20,000
  points went 0.47 s to 0.14 s. Results agree with the old
  implementation to ~1e-16 rather than bit-exactly –
  [`stats::dist()`](https://rdrr.io/r/stats/dist.html) and
  `sqrt(rowSums(...))` accumulate in a different order – which is only
  observable for an edge sitting exactly on a `maximum_distance` cutoff.
  Non-euclidean metrics keep the general path.
- kNN networks no longer recompute distances when `maximum_distance` is
  set.
  [`dbscan::kNN`](https://michael.hahsler.net/dbscan/reference/kNN.html)
  already returns them and the recompute went through the per-edge loop
  above, so asking for a cutoff cost 11x: at 50,000 points a spatial kNN
  network went 1.89 s with a cutoff against 0.17 s without. Both are now
  ~0.19 s. Using the search’s own distances is also the self-consistent
  choice – the cutoff now filters on whatever metric the search used.

### bug fixes

- `getSpatialNetwork(output = "networkDT")` and `output = "igraph"` now
  work when the network is a GiottoDisk `parquetEdgeStore`, which is
  what a backed project holds. Previously the store was handed straight
  to
  [`as.data.table()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.data.table.md)
  and the call failed with *cannot coerce class parquetEdgeStore*, so
  every consumer of the edge table –
  [`annotateSpatialNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/annotateSpatialNetwork.md),
  and `cellProximityEnrichment()` built on top of it – was unusable on a
  backed object. The `networkDT` form renames the store’s
  `from_id`/`to_id` to the `from`/`to` that the rest of the suite
  expects.
- `getNearestNetwork(output = "data.table")` and `output = "igraph"`
  gained the same store handling; both previously failed with *Must
  provide a graph object* on a backed project. The two accessors now
  share one reader so they cannot drift apart again.
- [`createNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNetwork.md)
  on a `giotto` object with a `radiusNetworkParam` now measures `eps` in
  spatial coordinates. It inherited the nearest-neighbour method, whose
  default is `space = "expression"`, so a radius given in microns was
  silently applied to PCA coordinates. Pass `space = "expression"` for
  the old behaviour.

### changes

- Network construction now reports when nodes are left with no edges: “N
  of M node(s) have no edges and are omitted from the network”. Such a
  node is not a vertex of the resulting graph, so it silently disappears
  from every downstream result – proximity enrichment, motifs,
  neighbourhood composition – and the analysed cell count quietly stops
  matching the input. This is easy to cause by accident, since the
  Delaunay default `maximum_distance = "auto"` trims long edges and on a
  clustered section can strand a few hundred cells. Behaviour is
  unchanged; it is now visible.

### documentation

- [`createSpatialDelaunayNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialDelaunayNetwork.md)
  gained a *Choosing a Delaunay backend* section. All three backends
  return the identical triangulation (the same 149,978 edges on 50,000
  uniform points), but `deldir` – the default – is the slowest by orders
  of magnitude: 21.1 s against `delaunayn_geometry`’s 0.20 s at 50,000
  points, and ~363 s against 0.94 s at 200,000, where it also peaks at
  2.9 GB against 0.24 GB. The default is unchanged; the recommendation
  is now written down.

### internal

- `.calculate_distance_and_weight()` removed. It had no callers anywhere
  in the suite and contained a `by = seq_len(nrow())` per-row
  [`stats::dist()`](https://rdrr.io/r/stats/dist.html) loop –
  unreachable, but a trap for whoever wired it up next.

### changes

- `.ome.tif` and other tifs GDAL cannot open directly are now read
  through a GDAL VRT built over their JPEG-2000 tiles, so JPEG-2000
  images load without python. This covers every 10x Xenium morphology
  image, and Aperio SVS whole-slide images.
  [`to_simple_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)
  is unchanged and remains the fallback for qptiff and other codecs.

- [`tif_metadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tif_metadata.md)
  reads the XML from the `ImageDescription` tag in R. is only needed now
  for formats that keep their metadata in private binary tags (lsm,
  fluoview, nih, micromanager).

- [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  on a JPEG-2000 mask now takes the mask workflow. It previously fell
  through to the vector-file workflow and failed there, because GDAL’s
  missing-codec warning aborted the raster branch.

- `h5_file` param in
  [`createGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_giotto.md)
  is deprecated; use `backend` instead.

- `overlapInfo` class exported as an extension point.

- [`updateGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/updateGiottoObject.md)
  now upgrades pre-0.6.0 objects to initialize the new `source` slot,
  and migrates `spatialNetworkObj` / `nnNetObj` to the new igraph-based
  storage (see breaking changes).

- [`createNearestNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNearestNetwork.md),
  [`createSpatialDelaunayNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialDelaunayNetwork.md),
  and
  [`createSpatialKNNnetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createSpatialKNNnetwork.md)
  are now thin wrappers over
  [`createNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNetwork.md).
  Behavior is preserved.

- [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  gained an `igraph` method, and the `spatialNetworkObj` / `nnNetObj`
  methods now forward to whatever `@network` holds rather than testing
  its class. A backed network is reached by its own class registering a
  [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  method. Results are unchanged.

- [`as.data.table()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.data.table.md)
  methods added for `spatialNetworkObj` and `nnNetObj`, returning the
  edge table. Same re-dispatch shape as
  [`as.igraph()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.igraph.md).

- `networkParam` objects are now list-backed like the other four param
  families, so their parameters are reached with `$` and offer
  autocomplete via
  [`.DollarNames()`](https://rdrr.io/r/utils/rcompgen.html).
  `kNNNetworkParam(k = 30)$k` works; previously `$` returned `NULL` for
  every name, because these were the one family declaring typed slots
  instead of using `@param`. The `@param` slot was consequently dead on
  every network param and is now the storage.

  - **Breaking:** `param@k` and friends no longer work – use `param$k`.
    No slot other than `@param` remains on `kNNNetworkParam`,
    `sNNNetworkParam` or `delaunayNetworkParam`.
  - What the slot types used to catch is now caught by `checkmate` in
    the constructors, and closer to the call site:
    `kNNNetworkParam(k = "banana")` reports a failed assertion on `k`
    rather than an invalid-object error. The types were never structural
    – `dbscan` and the edge filter truncate doubles internally, so an
    un-coerced `k` produced identical networks.
  - [`.DollarNames()`](https://rdrr.io/r/utils/rcompgen.html) unions the
    params a class takes with those actually set. Assigning `NULL` drops
    an entry as it does in the other families, so the set alone would
    hide any param left at a `NULL` default – kNN’s `maximum_distance`
    is one, and it completes regardless.

### breaking changes

- Network subobject storage migrated from `data.table` to `igraph`:
  - `spatialNetworkObj`: `@networkDT` → `@network` (igraph),
    `@networkDT_before_filter` → `@unfiltered` (igraph)
  - `nnNetObj`: `@igraph` → `@network`
  - [`updateGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/updateGiottoObject.md)
    migrates serialized pre-0.6.0 objects. The same migration runs
    on-load via `initialize()` so legacy subobjects passed to setters
    ([`setSpatialNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setSpatialNetwork.md),
    [`setNearestNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setNearestNetwork.md))
    are upgraded transparently.
- [`getSpatialNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getSpatialNetwork.md)
  `output` choices changed: `"networkDT_before_filter"` →
  `"unfiltered"`; new option `"igraph"` returns the underlying graph
  directly.
- `spat_net_to_igraph()` removed. It was exported here but never called
  here: its only callers were `Giotto::spatialSplitCluster()` and
  `Giotto::identifyTMAcores()`, and its contract – undirect with
  `mode = "each"`, strip edge attributes – served their clustering
  helpers rather than any general coercion. It now lives in {Giotto} as
  an internal. Use
  [`as.igraph()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.igraph.md)
  for the graph a network subobject holds; it returns the slot
  unchanged, matching `getSpatialNetwork(output = "igraph")`. Undirect
  with
  [`igraph::as_undirected()`](https://r.igraph.org/reference/as_directed.html)
  if that is wanted.
- Removed exported helpers `convert_to_full_spatial_network()` and
  `convert_to_reduced_spatial_network()`. The edge table is now an
  igraph; use `igraph::as_data_frame(net, what = "edges")` if a
  data.table form is needed.
- Geometric-transform methods
  ([`flip()`](https://giotto-suite.github.io/GiottoClass/dev/reference/flip.md),
  [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md),
  [`t()`](https://giotto-suite.github.io/GiottoClass/dev/reference/transpose.md),
  [`spin()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spin.md),
  [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md),
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md))
  are no longer defined on `spatialNetworkObj`. Graph topology is
  invariant under these transforms; gobject-level walkers skip the
  spatial-network slot.
- `create_average_detection_DT()` removed. No callers remained in the
  suite once Giotto’s gini markers moved onto
  `analyzeData(x, analyzeParam("feat_stats"), groups = )`, whose
  `perc_cells` column is the same statistic.
  [`create_average_DT()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_average_DT.md)
  is retained because
  [`create_cluster_matrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_cluster_matrix.md)
  needs it and GiottoClass cannot depend on Giotto, but it duplicates
  that verb’s `mean_expr` and should not be used in new code.

### bug fixes

- `createGiottoPolygon(make_valid = TRUE)` now has an effect on
  `data.frame` input. The `data.frame` method declared `make_valid` but
  never forwarded it, and `.evaluate_spatial_info()` ignored it on the
  table branch, so the argument was accepted and dropped. Only file and
  `SpatVector` input were ever made valid.

- Making polygons valid no longer shifts the attribute table.
  `makeValid()` drops geometries that GEOS repairs into lines, but
  leaves their attribute rows in place, so every `poly_ID` after the
  first dropped polygon named the wrong geometry. Affected
  [`combineGeom()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combine_split_geoms.md),
  z-stack aggregation,
  [`spatQuery()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatQuery.md)
  and `createGiottoPolygon(make_valid = TRUE)`, which previously errored
  instead. Degenerate polygons are now dropped with their attributes and
  reported by `poly_ID`.

- Polygons built from a `data.frame` now warn, naming the `poly_ID`s,
  when a ring has too few vertices to close.

- [`instructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_instructions.md)
  and `instructions<-()` no longer emit a deprecation warning on every
  access. They were implemented on top of the deprecated
  [`showGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/showGiottoInstructions.md)
  /
  [`readGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/readGiottoInstructions.md)
  /
  [`changeGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/changeGiottoInstructions.md)
  /
  [`replaceGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/replaceGiottoInstructions.md),
  so each read or write raised the warning belonging to a function the
  caller never used. The implementation now lives in internals; the four
  deprecated functions remain exported and keep warning, but only for
  code that calls them directly.

- [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  on an in-memory `spatialNetworkObj` returned `character(0)` for every
  network. It read `@network` as the `from`/`to` table the slot held
  before 0.6.0; `$` on an igraph is `NULL`, so a 855-edge network
  reported zero nodes. The disk-backed branch was unaffected.

- `spat_net_to_igraph()` failed with *please supply names for
  attributes*, from the same cause, and took its only two callers with
  it: `Giotto::spatialSplitCluster()` and `Giotto::identifyTMAcores()`
  were unusable on any in-memory spatial network. The function has since
  moved to {Giotto} (see breaking changes); both callers work again.

- `tif_metadata(node =)` returns a one-row `data.frame` when exactly one
  node matches, rather than transposing it into a single column.

- [`create_average_DT()`](https://giotto-suite.github.io/GiottoClass/dev/reference/create_average_DT.md)
  now selects each group’s cells by `cell_ID` rather than by position.
  It fetches the expression matrix and the cell metadata independently,
  and nothing guarantees the two share a cell order. Where they
  diverged, cells were labelled with another cell’s group. **Results
  will change for affected objects**; they were wrong before.

- [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  no longer loses polygons and `poly_ID`s when `mask_method = "single"`
  is used on a mask that encodes its background as a value instead of
  `NA`. Polygon parts are now indexed across mask values, so parts of
  different values no longer collide.

- [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  can read back a `giottoPolygon` or `giottoPoints` whose `SpatVector`
  has no attribute columns, which previously failed with
  `[names<-,SpatVector] incorrect number of names`.

- [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  and
  [`createGiottoPolygonsFromDfr()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  no longer depend on the row order of their `data.frame` input.
  Vertices are now grouped by `poly_ID` before the `SpatVector` is
  built; input ordered by coordinate instead of by polygon previously
  produced too many polygons, with the attributes – and so `poly_ID` –
  dropped. Attributes that do not align with the geometries now raise an
  error instead of being discarded silently.

- fix “unused argument (ids = FALSE)” when subsetting a `giottoPolygon`
  object

- skip 0-entry `giottoPoints` in subset paths

- documentation fix in `methods-extract`

### enhancements

- [`addCellMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addCellMetadata.md)
  and
  [`addFeatMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addFeatMetadata.md)
  now auto-detect a `cell_ID` / `feat_ID` column on `new_metadata`
  (including the column auto-added from a named vector) and route
  through key-based merge regardless of the caller’s `by_column` value.
  Positional `cbind` is fragile when input row order does not match
  metadata row order; the key-based path is safe by construction.
  Positional input without a key column still works for backwards
  compatibility but now emits a warning so callers can opt in to safe
  alignment.
- Slot-accessor S4 generics widened with contract-stable formals
  (`spat_unit`, `feat_type`, `name`, `polygon_name`) so IDE autocomplete
  surfaces them past `gobject`. Setter method defaults for `name`
  (`"raw"`, `"pca"`, `"sNN.pca"`, `"enrichment"`, `"cell"`) moved out of
  the formals and into an explicit body-side fallback after
  `read_s4_nesting()`, allowing `name` on the generic without breaking
  the “user-supplied vs subobject-derived” resolution.
  `match.call`-based detection replaced with plain `is.null(name)`
  throughout.
- `getExpression` adopts `name` as the canonical formal alongside
  `values` (now a back-compat alias); they error if both supplied and
  differ.
- accessor generic formals aligned to one shared contract. Three
  generics deviated from it, which mattered once the formals moved onto
  the generics (S4 requires methods to match the generic’s shared formal
  names and order, so the odd ones out could not be written against the
  common contract): `setMultiomics(result=)` and
  `setGiottoImage(image=)` are now `x` like every other setter, and
  `getPolygonInfo(polygon_name=)` is now `name`. The old names remain as
  deprecated aliases via `deprecate_param()` and continue to work with a
  warning. Positional calls are unaffected. Following the existing
  convention (`calculateOverlap(spatial_info)`,
  `getExpression(values)`), the aliases live on the methods only and
  reach them through the generic’s `...`, so dispatch signatures are
  unchanged.
- `image_type` formal removed from
  [`getGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getGiottoImage.md),
  [`setGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiottoImage.md),
  [`plotGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plotGiottoImage.md),
  and
  [`distGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/distGiottoImage.md).
  The param had been deprecated for a long time and was a no-op in all
  four: the accessors never read it,
  [`plotGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plotGiottoImage.md)
  overwrote any supplied value by inspecting the class of the fetched
  image, and
  [`distGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/distGiottoImage.md)
  accepted only its default `"largeImage"`. Image class is determined
  from the object itself. Note this does not affect the `img_type`
  argument of
  [`list_images()`](https://giotto-suite.github.io/GiottoClass/dev/reference/list_images.md)
  /
  [`list_images_names()`](https://giotto-suite.github.io/GiottoClass/dev/reference/list_images_names.md),
  which is a working filter and is retained.

## GiottoClass 0.5.1 (2026/05/14)

### changes

- deprecated `area()` in favor of
  [`expanse()`](https://giotto-suite.github.io/GiottoClass/dev/reference/expanse.md)
- [`createExprObj()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createExprObj.md)
  no longer coerces to exotic matrix formats – `expression_matrix_class`
  param is deprecated
  - backed matrices (`HDF5Array`, `dbMatrix`, `IterableMatrix`) must be
    pre-constructed and directly passed to be used.
- added superseded note to
  [`createGiottoImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoImage.md)
  documentation
- [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  and
  [`overlapToMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/overlapToMatrix.md)
  param harmonization
- refactor of
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  and
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
- code reorganization for `classes.R`

### new

- [`aggregateFeatures()`](https://giotto-suite.github.io/GiottoClass/dev/reference/aggregateFeatures.md)
  giotto object wrapper function for running
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  and
  [`overlapToMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/overlapToMatrix.md)
- `overlapPointDT()` and `overlapIntensityDT()` classes to store
  overlaps relationships efficiently and help with aggregation pipeline
- `giottoBinPoints` class for efficient binned spatial points
- `rbind` method for `giottoPoints`
- `affine2d` class is now exported

### bug fixes

- [`overlaps()`](https://giotto-suite.github.io/GiottoClass/dev/reference/overlaps-generic.md)
  will now properly find image overlaps
- fix a naming bug when exporting images during save
- `SpatVector` -\> `data.table` coercion no longer returns empty when it
  has no attributes

### enhancements

- [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  for `giottoLargeImage`/`giottoAffineImage` is now lazy by default —
  uses
  [`terra::window()`](https://rspatial.github.io/terra/reference/window.html)
  instead of materializing a crop unless `write = TRUE` or a `filename`
  is given
- `giottoPoints`
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  gains a `sigma` param for Gaussian smoothing of rasterized density;
  `count = TRUE` (replaces `dens` param) is now the default
- image plotting rework – more params exposed, better defaults

## GiottoClass 0.4.12 (2025/12/12)

### bug fixes

- `seuratToGiottoV5()`/`giottoToSeuratV5()` updated for `layer` param
  (replacing `slot`)

### enhancements

- automatic checking for `"count"` column in feature info

### new

- `misc` slot for storing unstructured data

### enhancements

- escape hatch for gobject initialize checking. Set option
  `"giotto.init_check_severity"` to `"stop"` (default), or `"warning"`
  depending on needs.

## GiottoClass 0.4.10 (2025/09/30)

### bug fixes

- fix bug in spatial grid getter
  [\#1193](https://github.com/drieslab/Giotto/issues/1193) by RunBelief

### enhancements

- improvements to
  [`tif_metadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tif_metadata.md)
  and
  [`to_simple_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)

## GiottoClass 0.4.9 (2025/07/07)

### bug fixes

- fix irregular default x padding/shift behavior
  [\#1140](https://github.com/drieslab/Giotto/issues/1140) by rbutleriii

## GiottoClass 0.4.8 (2025/06/17)

### new

- [`calculateLabelProportions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateLabelProportions.md)
  for label proportions calculation from table, network neighbors, and
  polygon selections
- [`clusterData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/clusterData.md)
  generic for {bluster} integration

### changes

- [`calculateSpatCellMetadataProportions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateSpatCellMetadataProportions.md)
  now deprecated in favor of
  [`calculateLabelProportions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateLabelProportions.md)
- [`spatValues()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  2nd arg has been changed to `feats`

## GiottoClass 0.4.7 (2025/05/06)

### new

- `spatIDs()<-` for `giottoPolygon`
- [`combineGeom()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combine_split_geoms.md)
  and
  [`splitGeom()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combine_split_geoms.md)
  for `giottoPolygon`
- [`processData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/processData.md)
  generic and `processParam` class
- `svkey` metaprogramming object for storing `spatValue()` parameters
  for later eval.

### bug fixes

- fixes and updates for {spatialdata} and {anndata} interoperability.
- fix bug introduced in 0.4.6 with
  [`shear()`](https://giotto-suite.github.io/GiottoClass/dev/reference/shear.md)
  for `giottoPolygon`.
- fix {magick} `giottoAffineImage` realization when extent does not
  match the image dims ratio.
- fix `ext<-()` for `spatLocsObj`
- fix `ext<-()` for `giottoAffineImage`
- fix external affine matrix compatibility.
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md)
  now has `pre_multiply` param to switch between working with affine
  matrices defined for either pre or post-multiply. Pre is the general
  convention, but Giotto internally uses post. This will be addressed in
  a later update.
- fix `giottoToSeuratV5()` selection of a default image to use
- replace internal usage of deprecated create_spat_net_obj -\>
  createSpatNetObj and set_spatialNetwork -\> setSpatialNetwork when
  calculating spatial networks.
- fix
  [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  not preserving attributes from `data.table` inputs
- fix
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  error when a non-expected reticulate environment is already activated
  in the session
- fix
  [`createGiottoLargeImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoLargeImage.md)
  and
  [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  to align with {terra} `v1.8-21` `rast(noflip = TRUE)`
  [\#1102](https://github.com/drieslab/Giotto/issues/1102) by
  StevenWijnen and rbutleriii
- add fallback for when attributes do not match number of geometries in
  [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  so that poly_ID col is not dropped
- fix
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)when
  raster aggregation finds polygons with no values
- fix
  [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  dispatch on `character` so that it can access poly cleanup params
- fix incorrect `giottoInstructions` class in older objects now possible
  via
  [`updateGiottoObject()`](https://giotto-suite.github.io/GiottoClass/dev/reference/updateGiottoObject.md)
- Remove imports on deprecated {terra}
  [`convHull()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md),
  [`minRect()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md),
  [`minCircle()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md),
  in favor of
  [`hull()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md)
  usage [\#1153](https://github.com/drieslab/Giotto/issues/1153) by
  demographix
- Remove import on {terra} `area()`, define as new generic from
  {GiottoClass}
- fix
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  issue when there are multiple polygons and some only some of them have
  created centroids
  [\#304](https://github.com/drieslab/GiottoClass/issues/304)
- fix `joinGiottoObjects` polygon joins when there is more than one set
  of polygons
  [\#305](https://github.com/drieslab/GiottoClass/issues/305)

### changes

- `remove_background_poly` now defaults to `TRUE` during polygon
  ingestion
- move {magick} from imports to suggests
- {terra} `>=v1.8-21`
- deprecate
  [`spatQueryGiottoPolygons()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatQuery.md)
  in favor of more general
  [`spatQuery()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatQuery.md)
- deprecate
  [`ometif_metadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tif_metadata.md)
  in favor of
  [`tif_metadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tif_metadata.md)
- deprecate
  [`ometif_to_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)
  in favor of
  [`to_simple_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)

### enhancements

- `[[` can now be used to select channels in
  `giottoLargeImage`-inheriting objects
- [`XY()`](https://giotto-suite.github.io/GiottoClass/dev/reference/XY.md)
  replacement function for `SpatVector` now has `geomtype` param in case
  of `"none"` geometries
- `negate` param for negative selection in
  [`sliceGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/sliceGiotto.md)
- [`spatUnit()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  and
  [`featType()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  method for `giotto` to find existing spatial units and feature types
- expose `make_valid` param and `...` passing for
  [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  `data.frame` method
- [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  `part_col` param for generating multipolygons from `data.frame-like`
  inputs.
- [`combineCellData()`](https://giotto-suite.github.io/GiottoClass/dev/reference/combineCellData.md)
  `ext`, `xlim`, `ylim` cropping. (also background poly removal in case
  of cropping artefacts)
- large improvements to anndata and spatialdata converters (see
  [\#294](https://github.com/drieslab/GiottoClass/pull/294))
- `spatLocsObj` can now be created from `numeric` xy pairs and xyz
  triplets
- improvements to
  [`spatQuery()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatQuery.md)
- add support for qptiff in
  [`tif_metadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tif_metadata.md)
  and
  [`to_simple_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)
- [`as.matrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.matrix.md)
  for
  [`nnNetObj()`](https://giotto-suite.github.io/GiottoClass/dev/reference/nnNetObj-class.md)
  [\#262](https://github.com/drieslab/GiottoClass/issues/262)

## GiottoClass 0.4.6 (2025/01/17)

### bug fixes

- fix `gefToGiotto()` gene column reading
  [\#255](https://github.com/drieslab/GiottoClass/pull/255) by
  cmubioinformatics
- fix `plot(add = TRUE)` for adding on to rasterized point plots
- fix
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  when there are duplicate poly_IDs
- fix
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  `giottoPolygon`, `giottoAffineImage` method. (The `giotto`, `missing`
  method still needs work)
- fix
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  `giottoPolygon`, `giottoLargeImage` method that locked `name_overlap`
  to be
  [`objName()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  of `y`
- fix poly_ID generation when
  [`terra::makeValid()`](https://rspatial.github.io/terra/reference/is.valid.html)
  increases number of polys
- fix `giottoPoints`, `giottoPolygon`
  [`as.data.table()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.data.table.md)
  conversion when [`row()`](https://rdrr.io/r/base/row.html) = 0

### new

- [`names()`](https://giotto-suite.github.io/GiottoClass/dev/reference/names.md)
  and `names<-()` for `giottoLargeImage` inheriting objects to name
  image layers

### enhancements

- `make_valid` param for
  [`createGiottoPolygonsFromDfr()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  and
  [`createGiottoPolygonsFromGeoJSON()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)

## GiottoClass 0.4.5 (2024/12/09)

### enhancements

- `spatUnit()<-` and `featType()<-` `list` methods
- [`set_default_spat_unit()`](https://giotto-suite.github.io/GiottoClass/dev/reference/set_default_spat_unit.md)
  and
  [`set_default_feat_type()`](https://giotto-suite.github.io/GiottoClass/dev/reference/set_default_feat_type.md)
  now look for defaults when given `NA_character_` inputs as well.
- [`update_giotto_params()`](https://giotto-suite.github.io/GiottoClass/dev/reference/update_giotto_params.md)
  can now be turned off with `options("giotto.update_param" = FALSE)`

### bug fixes

- fix `giottoToSeuratV5()` Interoperability for Xenium Image
- fix
  [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  when no attributes information is provided
- fix
  [`createGiottoPolygonsFromGeoJSON()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  reading from json GeometryCollection type inputs

## GiottoClass 0.4.4 (2024/11/14)

### bug fixes

- fix cell metadata desyncing after
  [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
- fix
  [`readExprMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/readExprMatrix.md)
  when IDs are numerical barcodes
- fix `giottoAffineImage` not being detected during
  [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  image export step.
- fix `giottoAffineImage`
  [`reconnect()`](https://giotto-suite.github.io/GiottoClass/dev/reference/reconnect.md)
  method

### enhancements

- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  now has `include_feat_coord` param. If `FALSE`, transcript coordinates
  will be dropped during saving, which will make the object much less
  memory intensive.
- [`saveGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/saveGiotto.md)
  now has a `export_image` param. If `FALSE`, the image will not be
  re-exported during the save process. (They can still be reconnected)

## GiottoClass 0.4.2 (2024/10/30)

### bug fixes

- fix default method setting in
  [`createNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNetwork.md)
  for “delaunay” networks
- fix y spacing of
  [`makePseudoVisium()`](https://giotto-suite.github.io/GiottoClass/dev/reference/makePseudoVisium.md)

### changes

- [`makePseudoVisium()`](https://giotto-suite.github.io/GiottoClass/dev/reference/makePseudoVisium.md)
  `micron_scale` (multiplicative scalefactor to get micron scaled
  values) supercedes `micron_size` which used the inverse.

## GiottoClass 0.4.1 (2024/10/28)

### new

- [`buffer()`](https://giotto-suite.github.io/GiottoClass/dev/reference/buffer.md)
  for `giottoPolygon`, `giottoPoints`, `spatLocsObj`. Default is to crop
  by voronoi borders with
  [`settleGeom()`](https://giotto-suite.github.io/GiottoClass/dev/reference/settleGeom.md)
- [`settleGeom()`](https://giotto-suite.github.io/GiottoClass/dev/reference/settleGeom.md)
  for `giottoPolygon` and `SpatVector` for finding non overlapping
  borders determined by voronoi

## GiottoClass 0.4.0 (2024/10/27)

### breaking changes

- stop exporting deprecated internal accessors
- terra requirement raised to 1.7.41 for
  [`minCircle()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md)

### bug fixes

- fix
  [`dimnames()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dimnames.md)
  for some subobjects
- fix `joinGiottoObject()` for gobjects with only poly and point data
  [\#233](https://github.com/drieslab/GiottoClass/issues/233)
- fix `joinGiottoObject()` for gobjects with image intensity overlaps
  features
- fix subsetting error due to expression `matrix` drop to `numeric` when
  only one cell is left
- `shift_vertical_step` and `shift_horizontal_step` args in
  [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  when numeric now shift by steps based on the dims of the image instead
  of just by the numerical value provided.
- fix feature metadata not being mixedsorted after join
- fix non-inclusive subsetting when not all minmax values are supplied
  to
  [`subsetGiottoLocs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/subsetGiottoLocs.md)
- fix `giottoAffineImage` loading after being saved

### enhancements

- python packages to install through pip is now settable in
  [`installGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  [\#224](https://github.com/drieslab/GiottoClass/issues/224)
- `giotto` `initialize()` and slot checking behavior can be toggled now
  using `'giotto.init'` and `'giotto.check_valid'` options.
  [\#946](https://github.com/drieslab/Giotto/issues/946) by rbutleriii
- [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  now only initializes and performs checks once all items are added if a
  `list` input is provided.
- [`instructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_instructions.md)
  with no args will now call
  [`createGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_instructions.md).
  You can also supply named args.
- `instructions(gobject, param)` and `instructions(gobject, param)<-`
  will now work for `giottoInstructions` objects for convenience.
- `[`, `[[`, `$`, `$<-`, and
  [`subset()`](https://rdrr.io/r/base/subset.html) for `giotto` see
  [`?GiottoClass::subset_giotto`](https://giotto-suite.github.io/GiottoClass/dev/reference/subset_giotto.md)
- `subset` for
  [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  and
  [`featIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
- [`objName()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md),
  [`spatUnit()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md),
  [`featType()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  generics now return `NA_character_` instead of erroring when used on
  unsupported classes.
- [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md)
  and `ext<-()` can now be used to get and set extent of `affine2d`
- [`rownames()`](https://giotto-suite.github.io/GiottoClass/dev/reference/row-plus-colnames-generic.md),
  [`colnames()`](https://giotto-suite.github.io/GiottoClass/dev/reference/row-plus-colnames-generic.md),
  [`dimnames()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dimnames.md)
  for `giotto`
- [`spatValues()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  can get values from multiple spatial units.
- [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  now works with anything
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
  can read
- [`createGiottoLargeImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoLargeImage.md)
  now works with anything
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
  can read

### new

- [`sliceGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/sliceGiotto.md)
  for pulling out specific spatial units and feature types as
  independent `giotto` objects
- [`splitGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/splitGiotto.md)
  for splitting a Giotto object into a list of Giotto objects based on a
  cell metadata column
- [`as.list()`](https://rdrr.io/r/base/list.html) method for `giotto` to
  dump the data as a list of subobjects
- [`XY()`](https://giotto-suite.github.io/GiottoClass/dev/reference/XY.md)
  and `XY<-()` for accessing and setting coordinate values of subobjects
  as `matrix`
- terra
  [`convHull()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md),
  [`minRect()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md),
  [`minCircle()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hull.md)
  for Giotto spatial vector classes
- `area()` for `SpatVector` and `giottoPolygon`

## GiottoClass 0.3.5 (2024/08/28)

### breaking changes

- [`set_giotto_python_path()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  will now also initialize python env to set by default and print which
  python env is active, but otherwise do nothing if any python env has
  already been initialized.
- deprecated
  [`readGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/readGiottoInstructions.md),
  [`showGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/showGiottoInstructions.md),
  [`changeGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/changeGiottoInstructions.md),
  [`replaceGiottoInstructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/replaceGiottoInstructions.md)
  in favor of
  [`instructions()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_instructions.md)
  generic

### bug fixes

- intensity images now automatically scale to estimated highest value
- `giottoPolygon`
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  default `max_poly` raised to `1e6`
- `giottoInstructions` no longer lose class when specific params are
  replaced
- [`ometif_to_tif()`](https://giotto-suite.github.io/GiottoClass/dev/reference/to_simple_tif.md)
  now checks for *imagecodecs* package as well
- `anndataToGiotto()` and `giottoToAnndata` now check for *anndata*
  package as well.
- fix
  [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
  `"z_stack"` join method
- fix error in documentation
  [\#214](https://github.com/drieslab/GiottoClass/issues/214) by
  shaojunyu
- fix error in
  [`installGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  [\#1006](https://github.com/drieslab/Giotto/issues/1006) by
  13954380607

### enhancements

- [`print()`](https://rdrr.io/r/base/print.html) method for
  `giottoInstructions`
- [`rbind()`](https://rdrr.io/r/base/cbind.html) for `spatLocsObj`

## GiottoClass 0.3.4 (2024/08/04)

### bug fixes

- hotfix anndata matrix support
  [\#216](https://github.com/drieslab/GiottoClass/issues/216) by
  wwang-chcn

## GiottoClass 0.3.3 (2024/07/29)

### bug fixes

- fix flipping issue with `giottoAffineImage` for certain affine
  transforms

### enhancements

- `missing` method for
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md)
  instantiates an `affine2d` object

## GiottoClass 0.3.2 (2024/07/26)

### breaking changes

- python environment installation and how it relates to default settings
  such as .condarc may have changed.
- `giottoImage` `name` slot now requires `character` and will not accept
  `NULL`

### bug fixes

- [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  no longer errors with similarly named spat_units or feat_types
  (e.g. “cell” and “new_cell” would previously throw an error)
- fix in `giottoToSpatialExperiment()`
- fix for `giottoToSeuratV5` for cosmx mini dataset
  [\#989](https://github.com/drieslab/Giotto/issues/989) by
  guillermoturiel
- fix issue with prints in `createGiottoCosMxObject()`
  [\#960](https://github.com/drieslab/Giotto/issues/960) by GBeattie

### enhancements

- `verbose` param for
  [`createNearestNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNearestNetwork.md)
- [`checkGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  in addition to full filepaths, also now supports name of environment
  or installation directory
- [`installGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md),
  [`removeGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  now have `conda` param for setting path to conda executable and
  `envname` param for specifying environment by name
- [`installGiottoEnvironment()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_python.md)
  now has `confirm` param for skipping path input checks
- [`t()`](https://giotto-suite.github.io/GiottoClass/dev/reference/transpose.md)
  for `giotto` now affects images as well.

### new

- [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md)
  for `giottoPolygon`, `giottoPoints`, `spatLocsObj`, `giotto`
- [`shear()`](https://giotto-suite.github.io/GiottoClass/dev/reference/shear.md)
  for `giottoPoints`, `giottoPolygon`, `spatLocsObj`, `affine2d`
- `affine2d` class for accumulating linear transforms to be used with
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md)
- `initialize()`, `[`, `$`,
  [`show()`](https://giotto-suite.github.io/GiottoClass/dev/reference/show.md),
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md),
  methods for `affine2d`
- [`spin()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spin.md),
  `rescale`,
  [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md),
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md),
  [`flip()`](https://giotto-suite.github.io/GiottoClass/dev/reference/flip.md),
  [`shear()`](https://giotto-suite.github.io/GiottoClass/dev/reference/shear.md)
  [`t()`](https://giotto-suite.github.io/GiottoClass/dev/reference/transpose.md)
  methods for `affine2d`
- `giottoAffineImage` class for just-in-time affine transformed images
- `initialize()`, method for `giottoLargeImage`
- `initialize()`,
  [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md),
  [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md),
  [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md),
  [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md),
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md),
  methods for `giottoAffineImage`
- [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md)
  method for `giottoImage`
- [`spin()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spin.md),
  [`shear()`](https://giotto-suite.github.io/GiottoClass/dev/reference/shear.md),
  [`affine()`](https://giotto-suite.github.io/GiottoClass/dev/reference/affine.md),
  [`flip()`](https://giotto-suite.github.io/GiottoClass/dev/reference/flip.md),
  [`t()`](https://giotto-suite.github.io/GiottoClass/dev/reference/transpose.md)
  methods for `giottoAffineImage` and `giottoLargeImage` (which converts
  to `giottoAffineImage`)
- `as()` conversion from `giottoLargeImage` to `giottoAffineImage`
- `.get_centroid_xy()` internal for getting numeric centroid xy values
  of any object that responds to
  [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md)
- `.bound_poly()` internal for generating a dummy polygon from the
  extent of any object that responds to
  [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md)
- `.aff_shift_2d()`, `.aff_shift_2d<-()`, `.aff_linear_2d`,
  `.aff_linear_2d()<-` internals for accessing and manipulating affine
  matrices

## GiottoClass 0.3.1 (2024/05/21)

### bug fixes

- allow passing of additional params with
  [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  with `...`
- [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md)
  can now perform z shifts when start `spatLocsObj` has no z information
- fix bug in
  [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
  after v0.3.0 where it looks for the now non-existent `@largeImages`
  slot
- fix bug in `.update_image_slot()` after v0.3.0 where a NULL
  `@largeImages` slot will result in an error
- fix bugs in
  [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md)
  and
  [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md)
  methods for `giotto` when setting a default `spat_unit` and
  `feat_type`

### enhancements

- [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
  extent detection and xshift defaults now depend on
  [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md)
  of the gobject instead of any images (when available)
- [`joinGiottoObjects()`](https://giotto-suite.github.io/GiottoClass/dev/reference/joinGiottoObjects.md)
  now has a `dry_run` param for previewing where datasets will be
  spatially located after the join

### new

- `as()` conversion from `giottoLargeImage` to `array`
- [`as.matrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.matrix.md)
  method for
  [`spatLocsObj()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatLocsObj-class.md)

## GiottoClass 0.3.0 (2024/05/13)

### breaking changes

- deprecation of
  [`reconnect_image_object()`](https://giotto-suite.github.io/GiottoClass/dev/reference/reconnect_image_object.md),
  [`reconnect_giottoImage_MG()`](https://giotto-suite.github.io/GiottoClass/dev/reference/reconnect_giottoImage_MG.md)
  and
  [`reconnect_giottoLargeImage()`](https://giotto-suite.github.io/GiottoClass/dev/reference/reconnect_giottoLargeImage.md)
  internals in favor of simpler
  [`reconnect()`](https://giotto-suite.github.io/GiottoClass/dev/reference/reconnect.md)
  generic
- `giotto` `@largeImage` slot is removed. All images now exist in
  `@images` slot.
- backwards compatibility for S3 `spatialNetworkObj` removed
- Not finding a specific `spatialNetworkObj` with
  [`getSpatialNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/getSpatialNetwork.md)
  is now upgraded to an error instead of returning `NULL` to be in line
  with other accessors.
- backwards compatibility for bare `data.table` spatial coordinates
  information is removed

### bug fixes

- fix
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  params passing for `giottoPolygon` when `type = "centroid"`
- fix
  [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md)
  output for `giottoImage`
- [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md)
  and
  [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md)
  now also affect gobject attached images
  [\#945](https://github.com/drieslab/Giotto/issues/945) by rbutleriii

### enhancements

- use faster
  [`terra::rasterize()`](https://rspatial.github.io/terra/reference/rasterize.html)
  and
  [`terra::plot()`](https://rspatial.github.io/terra/reference/plot.html)
  instead of `scattermore::scattermoreplot()` for `giottoPoints`
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  method
- [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  `giottoPoints` method now plots density when `dens = TRUE`
- `show_max` param in
  [`density()`](https://giotto-suite.github.io/GiottoClass/dev/reference/density.md)
  and
  [`hist()`](https://giotto-suite.github.io/GiottoClass/dev/reference/hist.md)
  to plot the image object’s `max_window` setting
- [`.identify_background_range_polygons()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dot-identify_background_range_polygons.md)
  now finds any polygons larger than a threshold percentage than the
  overall extent of the `SpatVector` input.
- [`ext()`](https://giotto-suite.github.io/GiottoClass/dev/reference/ext.md)
  can now be used with `giotto` objects
  [\#945](https://github.com/drieslab/Giotto/issues/945) by rbutleriii
- `ext()<-` can now be used with `giottoImage`
- `as` conversion from `giottoLargeImage` to `giottoImage`
  (`giottoImage` is sampled)
- [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  works for `spatialNetworkObj`

### new

- new
  [`spatValues()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatValues.md)
  to get specific values from a `giotto` object in `data.table` format
- new `ometif_to_tif` to convert between .ome.tif and .tif
- new
  [`terra::density()`](https://rspatial.github.io/terra/reference/density.html)
  and
  [`terra::hist()`](https://rspatial.github.io/terra/reference/hist.html)
  wrappers for `giottoLargeImage`

## GiottoClass 0.2.3 (2024/03/12)

### bug fixes

- fix `saveGiotto` with `overwrite = TRUE`
  [\#870](https://github.com/drieslab/Giotto/issues/870) by rbutlerii
- fix
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  method param passing for `giottoLargeImage`. Ensure access to terra
  params

### enhancements

- `createGiottoPoints` `data.frame` method can now select which columns
  to use with `x_colname`, `y_colname`, `feat_ID_colname` params
- `giotto` now responds to spatial manipulation generics:
  [`t()`](https://giotto-suite.github.io/GiottoClass/dev/reference/transpose.md),
  [`flip()`](https://giotto-suite.github.io/GiottoClass/dev/reference/flip.md),
  [`rescale()`](https://giotto-suite.github.io/GiottoClass/dev/reference/rescale.md),
  [`spatShift()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatShift.md),
  [`spin()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spin.md)
- [`spatUnit()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  and
  [`featType()`](https://giotto-suite.github.io/GiottoClass/dev/reference/giotto_schema.md)
  are now vectorized
- internal `get_spatial_locations_list()` and
  `get_spatial_network_list()` accessors now accept “:all:” token to get
  all available, ignoring spat_unit

## GiottoClass 0.2.2 (2024/03/01)

### bug fixes

- fix
  [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  IDs being applied out of sync to mask values
- fix
  [`createGiottoPolygon()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  `character` method dispatch for `raster` inputs
- remove unused `fix_multipart` param in
  [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
- fix `giottoPolygon` ID caching after
  [`rbind()`](https://rdrr.io/r/base/cbind.html)

### enhancements

- [`createGiottoPolygonsFromMask()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPolygon.md)
  now has `ID_fmt` param for finer control of automatic `poly_ID`
  generation
- `.flip_spatvect()` internal for flipping `SpatVector` across arbitrary
  x and y vals

## GiottoClass 0.2.1 (2024/02/28)

### breaking changes

- `giotto` slot `versions` supercedes `OS_platform`. Used for tracking
  GiottoClass version.

### bug fixes

- fix `subsetGiotto` unused `on` argument
- fix `giotto` object saving when image intensities overlaps data are
  present.
- fix `exprObj`
  [`show()`](https://giotto-suite.github.io/GiottoClass/dev/reference/show.md)
  for small matrices
- fix `giotto`
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  method when working with image intensities data.

### new

- [`createNetwork()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createNetwork.md)
  hub function for creation of Giotto NN and spatial networks directly
  from matrices. Mainly for developers and advanced users.
- [`edge_distances()`](https://giotto-suite.github.io/GiottoClass/dev/reference/edge_distances.md)
  for calculating euclidean distances from numeric m x n `matrix`
  (nodes) and a `data.table` with *from* and *to* cols that define node
  connections.

### enhancements

- [`addCellMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addCellMetadata.md)
  and
  [`addFeatMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addFeatMetadata.md)
  now support merging on the names of provided vector and factor data
  with metadata *cell_ID*/*feat_ID*.

## GiottoClass 0.1.3 (2024/01/12)

### bug fixes

- fix unexpected sorting in
  [`addCellMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addCellMetadata.md)
  and
  [`addFeatMetadata()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addFeatMetadata.md)
  [\#853](https://github.com/drieslab/Giotto/issues/853) by rbutleriii

### new

- `init_gobject` param in
  [`loadGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/loadGiotto.md)
  to control whether object initialization is also performed after load
- vignette for image tools

### enhancements

- ID sorts now use
  [`gtools::mixedsort()`](https://rdrr.io/pkg/gtools/man/mixedsort.html)
  [\#853](https://github.com/drieslab/Giotto/issues/853) by rbutleriii
- more subobjects respond to `colnames`, `rownames`, `dimnames`
- [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  and
  [`show()`](https://giotto-suite.github.io/GiottoClass/dev/reference/show.md)
  now handle 3D `spatLocsObj`

## GiottoClass 0.1.2 (2024/01/02)

### Added

- Added: `max_window` and `colors` slots to `giottoLargeImage`. Use
  `GiottoClass:::.update_giotto_image()` to update outdated objects.
- Added:
  [`.bitdepth()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dot-bitdepth.md)
  internal function to detect image bitdepth from sampled values
- Added: re-export
  [`getMonochromeColors()`](https://giotto-suite.github.io/GiottoUtils/reference/getMonochromeColors.html)
  from *GiottoUtils*
- Added: `giottoPolygon`, `giottoLargeImage` method for
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
- Added: vignette for working with spatial classes
- Added: `output` param to
  [`.spatraster_sample_values()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dot-spatraster_sample_values.md).
  Can now return as sampled `data.frame`, `array`, `magick`, `EBImage`

### bug fixes

- param fixes in raster
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  workflows

## GiottoClass 0.1.1 (2023/12/16)

### Breaking Changes

- Removed:
  [`getRainbowColors()`](https://giotto-suite.github.io/GiottoUtils/reference/getRainbowColors.html)
  to *GiottoUtils*
- Removed: `get_prev_fname()` and `get_args()` to *GiottoUtils*
- Removed: `aggregateStacksPolygonsOLD()`

### Added

- Added: `.gstop()` for GiottoClass specific errors
- Added:
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  method for `dimObj`
- Added: [`ncol()`](https://rdrr.io/r/base/nrow.html) and
  [`nrow()`](https://rdrr.io/r/base/nrow.html) methods for `dimObj`
- Added: `dimObj` additional info now accessible using `$` and `$<-`
- Added: `spatEnrObj` cols now accessible using `$` and `$<-`
- Added:
  [`evaluate_input()`](https://giotto-suite.github.io/GiottoClass/dev/reference/evaluate_input.md)
  as exported wrapper for `evaluate` functions
- Added:
  [`as.polygons()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.polygons.md)
  `data.frame` method for correctly formatted data.tables (replaces
  internal `dt_to_spatvector_polygon()`)
- Added:
  [`as.polygons()`](https://giotto-suite.github.io/GiottoClass/dev/reference/as.polygons.md)
  `data.frame` method for correctly formatted data.tables (replaces
  internal `dt_to_spatvector_points()`)
- Added: autocompletes for `$` with `spatLocsObj`, `spatEnrObj`,
  `dimObj`, `cellMetaObj`, `featMetaObj`, `giottoPolygon`,
  `giottoPoints`
- Added: `toplevel_params` param to
  [`subsetGiottoLocs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/subsetGiottoLocs.md)
- Added: `spin`, `spatShift`, `rescale` methods for `data.frame`

### Changes

- Fixed: Provenance now not accidentally created as a list in
  [`addSpatialCentroidLocations()`](https://giotto-suite.github.io/GiottoClass/dev/reference/addSpatialCentroidLocations.md)
- Changed: `giottoPolygon`
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  now automatically switches to centroid plotting with more than 1e4
  polys
- Changed: Package internal functions now have `.` prefix

## GiottoClass 0.1.0 (2023/11/29)

### Breaking Changes

- Giotto subsetting rework

### Added

- Added: `terraVectData` as virtual parent class for `giottoPolygon` and
  `giottoPoints` classes
- Added: `$` and `$<-` methods for `terraVectData`
- Added: `ext<-()` method for `giottoPolygon`, `giottoPoints`
- Added:
  [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  method for `giottoLargeImage`, `giottoPoints`
- Added: `[` subsetting for `giottoPoints` and `giottoPolygon` with
  numerical, logical, and character (by ID)
- Added:
  [`as.sf()`](https://giotto-suite.github.io/GiottoClass/dev/reference/r_spatial_conversions.md)
  and
  [`as.stars()`](https://giotto-suite.github.io/GiottoClass/dev/reference/r_spatial_conversions.md)
  converters for `giottoPoints` and `giottoPolygon`
- Added:
  [`setGiotto()`](https://giotto-suite.github.io/GiottoClass/dev/reference/setGiotto.md)
  generic
- Added: `gap` param to
  [`tessellate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tessellate.md)
  which introduces a variable gap between the polygons tessellated
- Added:
  [`triGrid()`](https://giotto-suite.github.io/GiottoClass/dev/reference/generate_grid.md)
- Added:
  [`orthoGrid()`](https://giotto-suite.github.io/GiottoClass/dev/reference/generate_grid.md)
- Added: DelayedMatrixStats to suggests
- Added:
  [`calculateOverlap()`](https://giotto-suite.github.io/GiottoClass/dev/reference/calculateOverlap.md)
  and
  [`overlapToMatrix()`](https://giotto-suite.github.io/GiottoClass/dev/reference/overlapToMatrix.md)
  as generic functions for feature and image overlap aggregations

### Changes

- Improved: performance of gefToGiotto()
- Updated:
  [`spatIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  and
  [`featIDs()`](https://giotto-suite.github.io/GiottoClass/dev/reference/spatIDs-generic.md)
  methods for `giottoPolygon` and `giottoPoints` to allow returning
  non-unique IDs
- Added: check for
  [`plot()`](https://giotto-suite.github.io/GiottoClass/dev/reference/plot-generic.md)
  when `giottoPolygon` or `giottoPoints` objects contain no geometries
- Added: warning for
  [`crop()`](https://giotto-suite.github.io/GiottoClass/dev/reference/crop.md)
  when `giottoLargeImage`, `giottoPolygon`, `giottoPoints` objects are
  being cropped with an extent that does not include any information
- Changed: Conversion of
  [`createGiottoPoints()`](https://giotto-suite.github.io/GiottoClass/dev/reference/createGiottoPoints.md)
  to a generic function
- Deprecate: `radius` param in favor of `shape_size` for
  [`tessellate()`](https://giotto-suite.github.io/GiottoClass/dev/reference/tessellate.md)
- Fixed: python
  [`.install_github_link_pip()`](https://giotto-suite.github.io/GiottoClass/dev/reference/dot-install_github_link_pip.md)
  param
- Fixed: python `create_AnnData()` added to `globals.R`
