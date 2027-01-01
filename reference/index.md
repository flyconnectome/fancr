# Package index

## All functions

- [`BANC`](https://flyconnectome.github.io/fancr/reference/BANC.md) :
  Provisional template brain object for BANC
- [`BANC.surf`](https://flyconnectome.github.io/fancr/reference/BANC.surf.md)
  : Simplified tissue surface of BANC
- [`FANC.surf`](https://flyconnectome.github.io/fancr/reference/FANC.surf.md)
  : Simplified tissue surface of FANC
- [`banc_lr_position()`](https://flyconnectome.github.io/fancr/reference/banc_lr_position.md)
  : Predict whether a point is on the left or right of the BANC dataset
- [`choose_fanc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
  [`choose_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
  [`with_fanc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
  [`with_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
  : Choose or (temporarily) use the FANC autosegmentation
- [`dr_fanc()`](https://flyconnectome.github.io/fancr/reference/dr_fanc.md)
  : Print information about your FANC setup including tokens and python
  modules
- [`fanc4to3()`](https://flyconnectome.github.io/fancr/reference/fanc4to3.md)
  : Convert XYZ locations between FANC4 (autoseg) and FANC3 (CATMAID)
- [`fanc_cave_client()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_client.md)
  [`banc_cave_client()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_client.md)
  : Low level access to FANC's CAVE annotation infrastructure
- [`fanc_cave_query()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_query.md)
  [`banc_cave_query()`](https://flyconnectome.github.io/fancr/reference/fanc_cave_query.md)
  : Query FANC tables in the CAVE annotation system
- [`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md)
  [`fanc_segid_from_cellid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md)
  : Convert between FANC cell ids and root ids
- [`fanc_change_log()`](https://flyconnectome.github.io/fancr/reference/fanc_change_log.md)
  : Fetch change log information for one or more neurons
- [`fanc_ids()`](https://flyconnectome.github.io/fancr/reference/fanc_ids.md)
  : Return a vector of FANC root ids from diverse inputs
- [`fanc_islatest()`](https://flyconnectome.github.io/fancr/reference/fanc_islatest.md)
  : Check if a FANC root id is up to date
- [`fanc_latestid()`](https://flyconnectome.github.io/fancr/reference/fanc_latestid.md)
  : Find the latest id for a FANC root id
- [`fanc_leaves()`](https://flyconnectome.github.io/fancr/reference/fanc_leaves.md)
  : Find the supervoxel identifiers of a FANC neuron
- [`fanc_partner_summary()`](https://flyconnectome.github.io/fancr/reference/fanc_partner_summary.md)
  [`fanc_partners()`](https://flyconnectome.github.io/fancr/reference/fanc_partner_summary.md)
  : Summarise the connectivity of FANC neurons
- [`fanc_read_l2dp()`](https://flyconnectome.github.io/fancr/reference/fanc_read_l2dp.md)
  [`fanc_read_l2skel()`](https://flyconnectome.github.io/fancr/reference/fanc_read_l2dp.md)
  : Read L2 skeleton or dotprops for FANC neurons using fafbseg-py
- [`fanc_rootid()`](https://flyconnectome.github.io/fancr/reference/fanc_rootid.md)
  : Find the root identifier of a FANC neuron
- [`fanc_scene()`](https://flyconnectome.github.io/fancr/reference/fanc_scene.md)
  : Return a sample Neuroglancer scene URL for FANC dataset
- [`fanc_set_token()`](https://flyconnectome.github.io/fancr/reference/fanc_set_token.md)
  : Set the token to be used to authenticate to FANC autosegmentation
  resources
- [`fanc_voxdims()`](https://flyconnectome.github.io/fancr/reference/fanc_voxdims.md)
  [`banc_voxdims()`](https://flyconnectome.github.io/fancr/reference/fanc_voxdims.md)
  [`fanc_nm2raw()`](https://flyconnectome.github.io/fancr/reference/fanc_voxdims.md)
  [`fanc_raw2nm()`](https://flyconnectome.github.io/fancr/reference/fanc_voxdims.md)
  [`banc_raw2nm()`](https://flyconnectome.github.io/fancr/reference/fanc_voxdims.md)
  [`banc_nm2raw()`](https://flyconnectome.github.io/fancr/reference/fanc_voxdims.md)
  : Handle raw and nm calibrated FANC coordinates
- [`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)
  : Convert xyz locations to root or supervoxel ids
- [`mirror_banc()`](https://flyconnectome.github.io/fancr/reference/mirror_banc.md)
  : Mirror points, neurons in BANC space
- [`mirror_banc_lm`](https://flyconnectome.github.io/fancr/reference/mirror_banc_lm.md)
  : Provisional mirroring registration for BANC (lanmarks+thin plate
  splines)
- [`read_fanc_meshes()`](https://flyconnectome.github.io/fancr/reference/read_fanc_meshes.md)
  : Read one or more FANC neuron meshes
- [`transform_fanc2manc()`](https://flyconnectome.github.io/fancr/reference/transform_fanc2manc.md)
  : Transform FANC to MANC
