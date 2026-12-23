#
# This file is part of AtomVM.
#
# Copyright 2026 Davide Bettio <davide@uninstall.it>
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#

# elixirc runs this script (-r option) before compiling exavmlib.
#
# exavmlib modules have the same names as the modules elixirc is running on, such as Code or Enum,
# but they have just a subset of their functions. Depending on the Elixir version, elixirc loads
# the modules it compiles, so it would replace its own modules and crash.
#
# Modules in a sticky directory cannot be replaced, but only once they are loaded: load all of them.
# elixirc also calls Logger, which is a separate application.

for app <- [:elixir, :logger] do
  {:ok, modules} = :application.get_key(app, :modules)
  :ok = :code.ensure_modules_loaded(modules)
  :ok = :code.stick_dir(String.to_charlist(Application.app_dir(app, "ebin")))
end

# Here a refused load is expected, do not log it as an error.
ignore_sticky = fn
  %{msg: {~c"Can't load module '~w' that resides in sticky dir\n", _args}}, _extra -> :stop
  _log_event, _extra -> :ignore
end

:ok = :logger.add_primary_filter(:ignore_sticky, {ignore_sticky, []})
