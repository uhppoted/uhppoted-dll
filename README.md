![build](https://github.com/uhppoted/uhppoted-dll/workflows/build/badge.svg)
![.NET](https://github.com/uhppoted/uhppoted-dll/workflows/dotnet/badge.svg)
![CCL](https://github.com/uhppoted/uhppoted-dll/workflows/ccl/badge.svg)


<div align="center">

_The primary repository for this project is hosted on codeberg: https://codeberg.org/uhppoted/uhppoted-dll_

_The [github repository](https://github.com/uhppoted/uhppoted-dll) will be kept up to date and maintained as a courtesy and for archival
releases but please use _codeberg_ for reporting issues, etc._
</div>


# uhppoted-dll

Shared library (DLL) for `uhppoted-core` with bindings and examples for:

- [C](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/C.md)
- [C++](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/C.md)
- [C#](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/csharp.md)
- [VB.NET](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/examples/dotnet/VB.NET) (contributed by [@threeeye](https://github.com/threeeye))
- [Python](https://codeberg.org/uhppoted/uhppoted-dll/tree/blob/doc/python.md)
- [Clozure Common Lisp](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/ccl.md)

3rd party bindings:
- [Rust](https://github.com/wouterdebie/uhppote-rs)

Supported operating systems:
- Linux
- MacOS
- Windows
- RaspberryPi (ARM7)

## Release Notes

The releases do not include binaries - cross-compiling a DLL/shared-lib is not simple because
the _cgo_ compiler links in a platfrom specific version of _glibc_. Building the DLL/shared-lib 
is straightforward (see below) and only requires _go_ and _cgo_ to be installed.

### Current Release

## [0.9.1](https://codeberg.org/uhppoted/uhppoted-dll/releases/tag/v0.9.1) - 2026-10-12

1. Migrated from _github_ to _codeberg_.
2. Updated to Go v1.27.
3. Added `set-firstcard` API bindings, examples and tests.
4. Added _firstcard_ field to `get-card`, `get-card-by-index` and `put-card` APIs.
5. Fixed C++ exception implementation.
6. Migrated .NET tests from _mono_ to _dotnet_.
7. Unified .NET/vs-mac and .NET/vs-win CLI examples.


## Installation

Requirements:
- Go v1.23+
- (Windows only) _mingw_
- (optional) make

The DLL/shared lib/dylib has to be built from source:

```
git clone https://codeberg.org/uhppoted/uhppoted-dll.git
cd uhppoted-dll
make build
```

If you prefer to build manually:
```
   git clone https://codeberg.org/uhppoted/uhppoted-dll.git
   cd uhppoted-dll
   go build -trimpath -buildmode=c-shared -o <lib> go/devices.go go/cards.go go/events.go go/time_profiles.go go/tasks.go go/main.go 
```

_NOTE_: The list of source files is required pending a fix for [cmd/cgo: inconsistent compiler behaviour when compiling a C.struct](https://github.com/golang/go/issues/52611#issuecomment-1120322135)_

Copy the generated DLL (Windows), shared lib (Linux) or dylib (MacOS) to the library search path for the platform:
- LD_LIBRARY (Linux)
- DYLIB_LIBRARY (MacOS)
- Windows - see [Dynamic-Link Library Search Order](https://docs.microsoft.com/en-us/windows/win32/dlls/dynamic-link-library-search-order)
- (OR) to the same folder as the project executable.

The usage for the language specfic bindings are described in their own documents:
- [C](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/C.md)
- [C++](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/C.md)
- [C#](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/csharp.md)
- [Python](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/python.md))
- [Clozure Common Lisp](https://codeberg.org/uhppoted/uhppoted-dll/blob/main/doc/ccl.md))


### `debug` lib

The `debug` shared-lib/DLL displays the parameters with which the function was invoked. It _fakes_ the call
to the real controller, returning a plausible response instead.

### `test` lib

The `test` shared-lib/DLL is included for integration testing and validates that the parameters with which a 
function is invoked match expected values. As with the `debug` lib, it does not access a real controller and
returns a fixed response.


#### Dependencies


## Documentation

- [C](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/doc/C.md)
- [C++](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/doc/C++.md)
- [C#](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/doc/csharp.md)
- [Python](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/doc/python.md)
- [Clozure Common Lisp](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/doc/ccl.md)

## API

- [`GetDevices`](#getdevices)
- [`GetDevice`](#getdevice)
- [`SetAddress`](#setaddress)
- [`GetListener`](#getlistener)
- [`SetListener`](#setlistener)
- [`GetTime`](#gettime)
- [`SetTime`](#settime)
- [`GetDoorControlState`](#getdoorcontrolstate)
- [`SetDoorControlState`](#setdoorcontrolstate)
- [`OpenDoor`](#opendoor)
- [`GetStatus`](#getstatus)
- [`GetCards`](#getcards)
- [`GetCard`](#getcard)
- [`GetCardByIndex`](#getcardbyindex)
- [`PutCard`](#putcard)
- [`DeleteCard`](#deletecard)
- [`DeleteCards`](#deletecards)
- [`GetEvent`](#getevent)
- [`GetEventIndex`](#geteventindex)
- [`SetEventIndex`](#seteventindex)
- [`RecordSpecialEvents`](#recordspecialevents)
- [`GetTimeProfile`](#gettimeprofile)
- [`SetTimeProfile`](#settimeprofile)
- [`ClearTimeProfiles`](#cleartimeprofiles)
- [`ClearTaskList`](#cleartasklist)
- [`AddTask`](#addtask)
- [`RefreshTaskList`](#refreshtasklist)
- [`SetPCControl`](#setpccontrol)
- [`SetInterlock`](#setinterlock)
- [`ActivateKeypads`](#activatekeypads)
- [`SetDoorPasscodes`](#setdoorpasscodes)
- [`GetAntiPassback`](#getantipassback)
- [`SetAntiPassback`](#setantipassback)
- [`SetFirstCard`](#setfirstcard)
- [`RestoreDefaultParameters`](#restoredefaultparameters)
- [`Listen`](#listen)

#### `GetDevices`

Retrieves a list of all UHPPOTE controllers that respond to a broadcast `get-device` request.

#### `GetDevice`

Retrieves the controller information for a specific UHPPOTE controller from the response to a `get-device` request. 

#### `SetAddress`

Sets the IPv4 address, subnet mask and gateway address for a controller.

#### `GetListener`

Retrieves the controller configured event listener IPv4 address:port and (optionally) the auto-send interval.

#### `SetListener`

Sets the controller event listener IPv4 address:port and the auto-send interval.

#### `GetTime`

Retrieves the controller date and time.

#### `SetTime`

Sets the controller date and time.

#### `GetDoorControlState`

Retrieves a door control state (`normally open`, `normally closed` or `controlled`) from the controller.

#### `SetDoorControlState`

Sets a door control state (`normally open`, `normally closed` or `controlled`) on the controller.

#### `OpenDoor`

Unlocks a door remotely.

#### `GetStatus`

Retrieves the controller current status. 

The controller status includes the most recently logged event but if the controller has no events
the `Event` field will have an index of 0 and all the other fields will be invalid.

#### `GetCards`

Retrieves the number of cards stored on a controller.

#### `GetCard`

Retrieves a stored card's information using the card number.

#### `GetCardByIndex`

Retrieves a stored card's information using an index into the card list.

#### `PutCard`

Adds or updates a card record on the controller.

Note:
    The UHPPOTE access controller has a weird behaviour around the PIN field. According to the SDK 
    documentation, valid PINs are in the range 0 to 999999. However the controller will accept a 
    PIN number out of that range and only keep the lower 7 nibbles of the 32-bit unsigned value.
    e.g:

    | PIN     | Hex value | Stored as (hex) | Retrieved as (hex) | Retrieved as (decimal) |
    |---------|-----------|-----------------|--------------------|------------------------|
    | 0       | 0x000000  | 0x000000        | 0x000000           | 0                      |
    | 999999  | 0x0f423f  | 0x0f423f        | 0x0f423f           | 999999                 |
    | 1000000 | 0x0f4240  | 0x000000        | 0x000000           | 0                      |
    | 1000001 | 0x0f4241  | 0x000000        | 0x000000           | 0                      |
    | 1048576 | 0x100000  | 0x000000        | 0x000000           | 0                      |
    | 1048577 | 0x100001  | 0x000000        | 0x000001           | 1                      |
    | 1999999 | 0x1E847F  | 0x0E847F        | 0x000001           | 951423                 |

    Like the _uhppote-core_ `put-card` implementation, the DLL implemenation returns an error 
    for an out of range PIN.

#### `DeleteCard`

Deletes a card record from the controller.

#### `DeleteCards`

Deletes all card records from the controller.

#### `GetEvent`

Retrieves a single stored event (by index) from the controller.

#### `GetEventIndex`

Retrieves the current value of the controller event index (typically used as a marker for events
that have been retrieved).

#### `SetEventIndex`

Sets the current value of the controller event index (typically used to update the marker for events
that have been retrieved).

#### `RecordSpecialEvents`

Enables or disables the door and relay events on a controller. 

#### `GetTimeProfile`

Retrieves a numbered time profile from the controller.

#### `SetTimeProfile`

Adds or updates a numbered time profile on the controller.

#### `ClearTimeProfiles`

Deletes all stored time profiles from a controller.

#### `ClearTaskList`

Clears the scheduled task list on a specific UHPPOTE controller, preparatory to using `AddTask` and `RefreshTask`. 

#### `AddTask`

Adds a scheduled task to the task list on a specific UHPPOTE controller. The task is not activated until `RefreshTaskList` is invoked. `ClearTaskList` should have been invoked prior to invoking a sequence of `AddTask` invocations to put the task list in a known state.

#### `RefreshTaskList`

Activates all tasks added by `AddTask`.

#### `SetPCCotrol`

Enables or disables remote host access control. 

If remote host access control is enabled, the access controller expects the host to communicate at least
once every 30 seconds otherwise it reverts to local control of access using the stored list of cards (the
communication is not required to be a 'set-pc-control' command - any command is sufficient). If the access
controller has reverted to local control because no message has been received from the host for more than
30 seconds, any subsequent communication from the remote host will re-establish remote control mode again.

#### `SetInterlock`

Sets a controller door interlock. 

The door interlock prevents a door from opening unless the interlock condition is valid for that door. The API takes
a byte value as the interlock mode, corresponding to one of the following modes:

| Value | Mode    | Description                                                                                                     |
|-------|---------|-----------------------------------------------------------------------------------------------------------------|
| 0     | none    | Any door can opened subject to access restrictions                                                              |
| 1     | 1&2     | Door 1 can be opened if 2 is closed and vice versa, doors 3 and 4 are not interlocked                           |
| 2     | 3&4     | Door 3 can be opened if 4 is closed and vice versa, doors 1 and 2 are not interlocked                           |
| 3     | 1&2,3&4 | Door 1 can be opened if 2 is closed and vice versa. Door 3 can be opened if 4 is closed (and vice versa)        |
| 4     | 1&2&3   | Door 1 can be opened if 2 and 3 are both closed, door 2 if 1 and 3 are closed and door 3 if 1 and 2 are closed  |
| 8     | 1&2&3&4 | A door can only be opened if all the other doors are closed                                                     |


#### `ActivateKeypads`

Activates and deactivates a controller reader access keypads. 

Note that the controllers do not provide the capability for activating or deactivating individual keypads.


#### `SetDoorPasscodes`

Sets up to four supervisor passcodes to allow keypad only access to a door.


#### `GetAntipassback`

Gets the controller anti-passback mode. The anti-passback will be one of the following:
- _disabled_
- _(1:2);(3:4)_
- _(1,3):(2,4)_
- _1:(2,3)_
- _1:(2,3,4)_

| Value | Mode          | Description                                                  |
|-------|---------------|--------------------------------------------------------------|
| 0     | _disabled_    | No anti-passback                                             |
| 1     | _(1:2);(3:4)_ | Doors 1 and 2 are interlocked, doors 3 and 4 are interlocked |
| 2     | _(1,3):(2,4)_ | Doors 1 and 3 are interlocked with doors 2 and 4             |
| 3     | _1:(2,3)_     | Door 1 is interlocked with doors 2 and 3                     |
| 4     | _1:(2,3,4)_   | Door 1 is interlocked with doors 2,3 and 4                   |

where _interlocked_ means a card will be swiped through a second time on a door until it has 
been swiped through at the _interlocked_ door. e.g: if the anti-passback mode is _(1,3):(2,4)_,
a card swiped through at either of doors 1 or 3 will be denied access at doors 1 and 3 until 
it has been swiped through at either of doors 2 or 4. Likewise a card swiped through at either
of doors 2 or 4 will be denied access at doors 2 and 4 until is has been swiped through at 
either of doors 1 or 3.


#### `SetAntipassback`

Sets the controller anti-passback mode. The anti-passback must be one of the following:
- _disabled_
- _(1:2);(3:4)_
- _(1,3):(2,4)_
- _1:(2,3)_
- _1:(2,3,4)_

| Value | Mode          | Description                                                  |
|-------|---------------|--------------------------------------------------------------|
| 0     | _disabled_    | No anti-passback                                             |
| 1     | _(1:2);(3:4)_ | Doors 1 and 2 are interlocked, doors 3 and 4 are interlocked |
| 2     | _(1,3):(2,4)_ | Doors 1 and 3 are interlocked with doors 2 and 4             |
| 3     | _1:(2,3)_     | Door 1 is interlocked with doors 2 and 3                     |
| 4     | _1:(2,3,4)_   | Door 1 is interlocked with doors 2,3 and 4                   |

where _interlocked_ means a card will be swiped through a second time on a door until it has 
been swiped through at the _interlocked_ door. e.g: if the anti-passback mode is _(1,3):(2,4)_,
a card swiped through at either of doors 1 or 3 will be denied access at doors 1 and 3 until 
it has been swiped through at either of doors 2 or 4. Likewise a card swiped through at either
of doors 2 or 4 will be denied access at doors 2 and 4 until is has been swiped through at 
either of doors 1 or 3.


#### `SetFirstCard`

Sets the _first card_ configuration for a controller managed door.


#### `RestoreDefaultParameters`

Resets a controller to the manufacturer default configuration.


#### `Listen`

Listens for controller events and forwards received events to a callback function for processing by the
application.


## Contributions

1. [VB.NET](https://codeberg.org/uhppoted/uhppoted-dll/tree/main/examples/dotnet/VB.NET) GUI example application authored by
   [@threeeye](https://github.com/threeeye).


