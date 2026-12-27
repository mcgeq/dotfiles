local platform = require("utils.platform")()
local default_shell = require("utils.shells")

local function file_exists(path)
  local f = io.open(path, "r")
  if f then
    f:close()
    return true
  end
  return false
end

local options = {
  default_prog = {},
  launch_menu = {},
}

if platform.is_win then
  if default_shell == "None" then
    default_shell = "cmd"
  end
  options.default_prog = { default_shell }
  options.launch_menu = {
    { label = " PowerShell v1", args = { "powershell" } },
    { label = " PowerShell v7", args = { "pwsh" } },
    { label = " Cmd", args = { "cmd" } },
    { label = " Nushell", args = { "nu" } },
  }
  local git_bash = "D:\\bin\\Git\\bin\\bash.exe"
  if file_exists(git_bash) then
    table.insert(options.launch_menu, {
      label = " GitBash",
      args = { git_bash },
    })
  end
elseif platform.is_mac then
  options.default_prog = { "/opt/homebrew/bin/fish" }
  options.launch_menu = {
    { label = " Bash", args = { "bash" } },
    { label = " Fish", args = { "/opt/homebrew/bin/fish" } },
    { label = " Nushell", args = { "/opt/homebrew/bin/nu" } },
    { label = " Zsh", args = { "zsh" } },
  }
else
  if default_shell == "None" then
    default_shell = "bash"
  end
  options.default_prog = { default_shell }
  options.launch_menu = {
    { label = " Bash", args = { "bash" } },
    { label = " Fish", args = { "fish" } },
    { label = " Nushell", args = { "nu" } },
    { label = " Zsh", args = { "zsh" } },
  }
end

return options
