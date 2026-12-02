# MPAS Atmosphere NUOPC Cap

This directory contains the NUOPC cap for the MPAS atmosphere core. The cap
wraps MPAS-A as a NUOPC model component, so a NUOPC driver can initialize it,
step it, and connect its fields to other components (ESMX, CMEPS, …).

The cap only exports fields at present; it advertises no imports. Every export
is a zero-copy view of an MPAS array: the `ESMF_Field` points at MPAS's own
memory, so values are current as soon as MPAS finishes a time step.

## Contents

| File | Module | Role |
|---|---|---|
| `mpas_nuopc_atm.F90` | `mpas_nuopc_atm` | The NUOPC cap: entry points and model state |
| `mpas_nuopc_geom.F90` | `mpas_nuopc_geom` | `mesh_class`: builds the `ESMF_Mesh` and `ESMF_DistGrid` from the MPAS mesh |
| `mpas_nuopc_field.F90` | `mpas_nuopc_field` | `field_class`: builds the `ESMF_Field`, plus the hookup table of supported fields |
| `mpas_nuopc_fieldlist.F90` | `mpas_nuopc_fieldlist` | `fieldlist_class`: a collection of fields, driven through the NUOPC phases together |
| `mpas_nuopc_struct.F90` | `mpas_nuopc_struct` | `struct_class`: wrapper for one MPAS struct pool (e.g. `mesh`, `diag_physics`) |
| `mpas_nuopc_config.F90` | `mpas_nuopc_config` | `config_class`: wrapper for the MPAS namelist configuration pool |
| `mpas_nuopc_parallelinfo.F90` | `mpas_nuopc_parallelinfo` | `parallelinfo_class`: wrapper for the MPAS parallel decomposition |
| `mpas_nuopc_macros.h` | — | Error-handling macros used by every file |

The files are organized in layers. Each arrow points from a module to a module
it uses:

```
NUOPC cap                      mpas_nuopc_atm
                    ┌───────────┬─────┴──┬────────────────────┐
                    v           v        v                    │
ESMF/NUOPC      fieldlist ──> field ──> geom ─────┐           │
helpers                         │        │        │           │
                                v        │        v           v
MPAS wrappers                struct <────┘  parallelinfo   config
                                │                 │           │
                                └──────────────┬──┴───────────┘
                                               v
MPAS                         MPAS domain (pools, parinfo, dminfo)
```

The ESMF/NUOPC helpers access MPAS data through the MPAS wrappers, so lookups
always get a return code and an ESMF log message instead of a null pointer.

## Building

Build MPAS with `NUOPC=true` and an external ESMF:

```sh
export ESMFMKFILE=/path/to/esmf.mk
make gnu CORE=atmosphere NUOPC=true
```

- `NUOPC=true` forces `MPAS_ESMF=external`, which requires `ESMFMKFILE`.
- The `nuopc` target in [../Makefile](../Makefile) compiles this directory and
  archives it, with the rest of MPAS-A, into
  `$(MPAS_NUOPC_LIBDIR)/libmpas_nuopc_atm.a`. It then copies
  `mpas_nuopc_atm.mod` to `$(MPAS_NUOPC_MODDIR)`. Both directories default to
  `lib/` and `mod/` under `MPAS_NUOPC_PREFIX`, which is the repository root by
  default.
- A consuming model needs only `mpas_nuopc_atm.mod`. The cap's public
  interface is just `SetServices` and `SetVM`; the helper modules are internal.

## Runtime requirements and limitations

- **One MPAS block per rank.** The `new_struct` and `new_parallelinfo`
  constructors fail if `domain%blocklist%next` is associated, so `new_mesh`
  fails too.
- **ESMF PET must equal MPAS rank.** `Advertise` checks
  `localPet == domain%dminfo%my_proc_id`. MPAS is initialized on the
  component's VM communicator, so this holds unless the driver remaps PETs.
- **Spherical meshes only.** `mesh_create` returns `ESMF_RC_NOT_IMPL` when
  `on_a_sphere` is false.
- **Coupling interval.** `Advance` runs one MPAS step, and NUOPC calls it
  repeatedly until the next coupling time, so the driver's coupling interval
  must be a whole multiple of `config_dt`.
- **Exports only.** No import fields are advertised.

## The cap: `mpas_nuopc_atm`

`SetServices` derives from `NUOPC_Model` and specializes these labels. It also
allocates the model state (`mpas_nuopc_atm_state`) and stores it as the
component's internal state.

| Phase (label) | Routine | What it does |
|---|---|---|
| `label_Advertise` | `Advertise` | Calls `mpas_init` on the VM's MPI communicator, builds the mesh (`new_mesh`), creates the export field list, creates each `ESMF_Field` on top of its MPAS array, and advertises the fields in the export state |
| `label_RealizeProvided` | `Realize` | Realizes the connected exports, removes the unconnected ones from the state, and marks the realized fields `Updated` with the current timestamp |
| `label_SetClock` | `SetClock` | Sets the model clock's time step from the MPAS clock, and stores `config_dt` for atm_core_run_step |
| `label_DataInitialize` | `DataInitialize` | Calls `atm_core_run_prepare`, keeps pointers to `config_restart_timestamp_name` and `config_apply_lbcs`, and sets `InitializeDataComplete` |
| `label_Advance` | `Advance` | Calls `atm_core_run_step` once |
| `label_Finalize` | `Finalize` | Destroys the field list, calls `mpas_finalize`, and frees the model state |

The field objects must exist before `Advertise` advertises them, so the mesh
and fields are created in `Advertise`, not later. That is also why MPAS is
initialized there.

With NUOPC `Verbosity` above 0, the cap prints the mesh summary and the field
table after `Advertise` and `Realize`. It also prints global field statistics
(count, min, max, mean) after every `Advance`.

## ESMF/NUOPC Helper Classes

### `mesh_class` (`mpas_nuopc_geom`)

```fortran
mesh = new_mesh(domain, rc)
call mesh%print_mesh(writePet=0, rc=rc)
call mesh%print_distgrid(writePet=0, rc=rc)
call mesh%destroy(rc)
```

Builds an `ESMF_Mesh` (`mesh%esmfmesh`) and its element `ESMF_DistGrid`
(`mesh%esmfdistgrid`) from the MPAS `mesh` pool.

- **Elements** are this rank's owned cells (`1..nCellsSolve`), in MPAS local
  order. Element IDs and the DistGrid's sequence indices are the MPAS global
  cell IDs (`indexToCellID`). Halo cells are not elements.
- **Nodes** are the MPAS vertices used by owned cells; node IDs are global
  vertex IDs (`indexToVertexID`).
- **Node owners.** ESMF needs exactly one owner per node, and every PET that
  shares the node must agree on it. A vertex's owner is the owner of the cell
  with the lowest global ID among the cells around it. Those cells are owned
  or in the first halo layer on every rank that sees the vertex, so all ranks
  pick the same owner without communicating. Cell owners come from
  `parallelinfo_class%getElemOwners`.
- **Corner order.** ESMF needs counter-clockwise corners seen from outside the
  sphere. The code computes each cell's winding and reverses the corners if
  it's negative, rather than assuming MPAS's convention. `mesh%nRevElem`
  records how many cells were reversed.
- **Coordinates** are in degrees (`ESMF_COORDSYS_SPH_DEG`), longitude in
  [0, 360). Element areas are `areaCell / sphere_radius²`, i.e. square
  radians. Earth's radius is used if `sphere_radius <= 0`.
- **Masks.** `landmask` from the `sfc_input` pool is the ESMF element mask.
  `mesh%landMask` and `mesh%oceanMask` are logical copies, 1 = land and
  0 = ocean as in the Registry.
- `mesh%print_mesh` gathers from every PET, so every PET must call it.
- `field%stats` gathers from every PET, so every PET must call it.
- `fieldlist%print_stats` gathers from every PET, so every PET must call it.

### `field_class` (`mpas_nuopc_field`)

```fortran
field = new_field(key, sd_name)              ! key from field_specs, NUOPC standard name
call field%initialize(domain, mesh, rc)      ! create ESMF_Field on the MPAS array
call field%advertise(state, rc)
call field%realize(state, rc)
call field%stats(rootPet, countv, minv, maxv, meanv, rc)
call field%destroy(rc)
```

Each field is keyed by an entry in the module's `field_specs` table, which maps
the key to an MPAS pool and variable name, its units, and whether it has an
ungridded dimension:

```fortran
field_spec("diag_physics_t2m", "diag_physics", "t2m", "K", .false.)
!          key                 pool            var    units ungridded
```

`initialize` looks up the spec, gets the MPAS array with
`struct_class%getArrayPtr(..., nPtr=mesh%nOwnElem)`, and creates the
`ESMF_Field` on that pointer with `meshloc=ESMF_MESHLOC_ELEMENT`:

- **1D** (`var(nCells)`): a rank-1 field.
- **Ungridded** (`var(nLevels, nCells)`, e.g. `tslb`): a rank-2 field with
  `gridToFieldMap=(/2/)`, i.e. the mesh dimension is the last one.

The field never owns its data. Don't deallocate it, and expect MPAS to
overwrite it every step. `destroy` destroys the `ESMF_Field` only if it was
never realized; a realized field belongs to the NUOPC state.

The field's typekind follows `RKIND`, so a single-precision MPAS build exports
R4 fields.

### `fieldlist_class` (`mpas_nuopc_fieldlist`)

```fortran
list = new_fieldlist([new_field(k1, s1), new_field(k2, s2), ...])
list = new_fieldlist(keys, sd_names)          ! alternative constructor
call list%dictionary_add(rc)                  ! add missing standard names to the NUOPC field dictionary
call list%initialize(domain, mesh, rc)
call list%advertise(state, rc)
call list%realize(state, rc)                  ! connected fields only
call list%realize(state, realizeAll=.true., rc=rc)
call list%data_initialize(clock, rc)          ! Updated=true and timestamp
call list%print(writePet=0, rc=rc)
call list%print_stats(writePet=0, rc=rc)
call list%finalize(rc)
```

Each method applies the corresponding `field_class` method to every field and
stops at the first error. `realize` removes advertised but unconnected fields
from the state, unless `realizeAll` is set.

## MPAS Wrapper Classes

All three wrappers follow the same conventions:

- They're built from the domain with `new_<name>(domain, ..., rc)` and hold a
  pointer into MPAS, never a copy of the pool.
- Every getter checks that the wrapper is associated and that the item exists.
  On failure it sets `rc` with an ESMF error that names the item.
- **`...Ptr` getters return a pointer** into MPAS memory. Writes through it
  change MPAS, and it sees MPAS's later updates. **`...Copy` getters return a
  snapshot.** The two are separate generics on purpose: Fortran can't resolve
  a generic on the `pointer` attribute alone, and the name tells the caller
  whether they're aliasing model memory.

### `struct_class` (`mpas_nuopc_struct`)

```fortran
s = new_struct(domain, 'mesh', rc)           ! any subpool of domain%blocklist%structs
call s%getDimCopy('nCellsSolve', n, rc)
call s%getConfigCopy('on_a_sphere', flag, rc)  ! configs stored in the struct pool
call s%getArrayPtr('verticesOnCell', p2, rc=rc)
call s%getArrayPtr('t2m', p1, nPtr=nOwned, rc=rc)
call s%getArrayCopy('indexToCellID', a, nCopy=nOwned, rc=rc)
name = s%getName()
```

| Generic | Specifics |
|---|---|
| `getConfigCopy` | character (deferred-length, trimmed), logical, integer, `real(RKIND)` |
| `getDimCopy` | integer |
| `getArrayPtr` | integer 1D/2D, `real(RKIND)` 1D/2D |
| `getArrayCopy` | integer 1D, `real(RKIND)` 1D |

The optional `nPtr` / `nCopy` limits the **last** dimension to `1:n`. MPAS
always puts the horizontal dimension (`nCells`, `nEdges`, `nVertices`) last,
so `n = nCellsSolve` selects the owned cells. Slicing the last dimension keeps
the pointer contiguous, and it starts at index 1. Don't pass `nPtr` for arrays
with no horizontal dimension; it would cut whatever dimension is last.

### `config_class` (`mpas_nuopc_config`)

```fortran
c = new_config(domain, rc)                   ! wraps domain%configs (the namelist)
call c%getPtr('config_dt', dtPtr, rc)        ! pointer into the namelist value
call c%getCopy('config_apply_lbcs', flag, rc)
```

`getPtr` and `getCopy` each support character, logical, integer and
`real(RKIND)`. The cap keeps pointers (`getPtr`) for values that
`atm_core_run_step` takes by reference.

`domain%configs` and `domain%blocklist%configs` are the same pool. Configs
that MPAS stores in a struct pool, such as `on_a_sphere` and `sphere_radius`
in `mesh`, are read with `struct_class%getConfigCopy` instead.

### `parallelinfo_class` (`mpas_nuopc_parallelinfo`)

```fortran
p = new_parallelinfo(domain, rc)             ! wraps domain%blocklist%parinfo
owners = p%getElemOwners(nCells, nCellsSolve, rc)
```

`getElemOwners` returns the owning MPI rank of every local cell, owned and
halo. Owned cells (`1..nOwnElem`) belong to this rank. A halo cell's owner is
the rank it's received from, so `parinfo%cellsToRecv%halos(:)%exchList` (one
linked list per halo layer, one node per neighbour, `endPointID` = that rank)
already names it. No communication is needed. It's an error if any local cell
ends up with no owner.

## Maintenance

### Add an export field

1. Add an entry to `field_specs` in `mpas_nuopc_field.F90`, naming the pool,
   variable, units and whether it has an ungridded dimension. The variable
   must be `real(RKIND)`, dimensioned `nCells` or `(n, nCells)`.
2. Add `new_field("<key>", "<standard_name>")` to the list in `Advertise` in
   `mpas_nuopc_atm.F90`. If the standard name isn't in the NUOPC field
   dictionary, call `export_fields%dictionary_add` before `advertise`.
3. Make sure the pool is allocated in the run you're testing. Pools controlled
   by MPAS packages may be absent, and `initialize` then fails with "Failed to
   find ... in struct".
