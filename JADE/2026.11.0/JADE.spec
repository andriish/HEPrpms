%global commit      87d2752eb90421ea9a9f2aebb35671c7086bbb0d
%global shortcommit %(c=%{commit}; echo ${c:0:7})
%global snapdate    20261207

# the libraries are static archives of old Fortran code: no LTO objects in them
%global _lto_cflags %{nil}
# no PIE executables: CERNLIB (LOCB/LOCF) needs the data of the programs (mcjade, superv, ...) below 4 GB, a PIE
# executable is loaded at a high address ("LOCB/LOCF: address ... exceeds the 32 bit address space"); the hardening of
# the build flags (redhat-hardened-cc1, redhat-hardened-ld) adds -fPIE and -pie over the settings of the CMake files
%undefine _hardened_build

Name:           JADE
Version:        2026.11.0
Release:        0.3.%{snapdate}git%{shortcommit}%{?dist}
Summary:        Software of the JADE experiment
# no licence file upstream; individual files keep the licence notices they came with
License:        LicenseRef-Callaway-Freely-redistributable
URL:            https://github.com/andriish/JADE
Source0:        https://github.com/andriish/JADE/archive/%{commit}/JADE-%{commit}.tar.gz

BuildRequires:  cmake
BuildRequires:  make
BuildRequires:  gcc-c++
BuildRequires:  gcc-gfortran
# the interpreter for the script manage_jade_data, which CMake installs
BuildRequires:  python3
BuildRequires:  blas-devel
BuildRequires:  lapack-devel
BuildRequires:  libX11-devel
BuildRequires:  libXt-devel
BuildRequires:  libXmu-devel
BuildRequires:  libXext-devel
BuildRequires:  libXaw-devel
BuildRequires:  libXau-devel
BuildRequires:  libxcb-devel
BuildRequires:  libXdmcp-devel
BuildRequires:  motif-devel
BuildRequires:  cernlib-devel
BuildRequires:  cernlib-static
BuildRequires:  HepMC3-devel
BuildRequires:  root-core
BuildRequires:  root-hist
BuildRequires:  root-tree
BuildRequires:  root-io
BuildRequires:  root-net
BuildRequires:  root-graf
BuildRequires:  root-graf-gpad
BuildRequires:  root-graf3d
BuildRequires:  root-matrix
BuildRequires:  root-mathcore

# manage_jade_data is a Python 3 script: the module sqlite3 is part of Python
Requires:       python3

%description
The software of the JADE experiment at PETRA (DESY): the reconstruction,
simulation and analysis programs (jadesoft, including the event display
jadez and the old Monte Carlo generators), the converter of HepMC3 events
to the JADE format, jtuple, fptobos/unpjad, jade_h2root, jadedatainfo
(the run table of a raw data file, with the energies and the dates of the runs) and
manage_jade_data (a Python script: the scan of the data tapes, the database of the tapes
and the dataset records).

%package        devel
Summary:        Static libraries and CMake configuration of the JADE software
Requires:       %{name}%{?_isa} = %{version}-%{release}
Requires:       cernlib-devel
Requires:       cernlib-static
Requires:       motif-devel
Requires:       blas-devel
Requires:       lapack-devel
Provides:       %{name}-static = %{version}-%{release}

%description    devel
The static libraries of the JADE software and the CMake package
configuration files JADEConfig.cmake and JADESOFTConfig.cmake.

%prep
%autosetup -n JADE-%{commit}

%build
%cmake -DJADE_TOOLCHAIN=GNU \
       -DCMAKE_INSTALL_LIBDIR=%{_lib} \
       -DCMAKE_VERBOSE_MAKEFILE:BOOL=ON
%cmake_build

%install
%cmake_install

%files
%doc README.md
%{_bindir}/*
# unversioned shared libraries of jtuple, linked by jzread and jtjob
%{_libdir}/libjtlib.so
%{_libdir}/libjtzread.so
%{_libdir}/libntuple.so
%dir %{_datadir}/JADESOFT
%{_datadir}/JADESOFT/lumi.dat
%{_datadir}/JADESOFT/cal
%{_datadir}/JADESOFT/examples
%{_datadir}/JADESOFT/F22BOW.HELP.DATASET
%{_datadir}/JADESOFT/F11OLS.GRAPHICS.PROFILE.MACROS
%{_datadir}/JADESOFT/cj623inp.dat
%{_datadir}/JADESOFT/cj623tab.dat

%files devel
%{_libdir}/*.a
%{_datadir}/JADESOFT/cmake
%{_datadir}/JADE

%changelog
* Wed Dec 16 2026 Andrii Verbytskyi <andrii.verbytskyi@mpp.mpg.de> - 2026.11.0-0.3.20261207git87d2752
- No PIE executables (undefine _hardened_build): CERNLIB LOCB/LOCF needs addresses below 4 GB

* Mon Dec 07 2026 Andrii Verbytskyi <andrii.verbytskyi@mpp.mpg.de> - 2026.11.0-0.2.20261207git87d2752
- Snapshot of the master branch (commit 87d2752): jadedatainfo, ze4vdatainfo and the
  Python script manage_jade_data (catalogue of the data tapes)

* Thu Nov 26 2026 Andrii Verbytskyi <andrii.verbytskyi@mpp.mpg.de> - 2026.11.0-0.1.20261126git54b9b5e
- Initial package, snapshot of the master branch (commit 54b9b5e)
