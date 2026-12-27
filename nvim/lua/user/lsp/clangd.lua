local function normalize(path)
  if not path or path == "" then return nil end
  return vim.fs.normalize(path)
end

local function first_executable(names)
  for _, name in ipairs(names) do
    local path = normalize(vim.fn.exepath(name))
    if path then return path end
  end
end

local function executable_sibling(path, sibling)
  path = normalize(path)
  if not path then return nil end
  local parent = vim.fs.dirname(path)
  if not parent then return nil end
  local candidate = normalize(vim.fs.joinpath(parent, sibling))
  if candidate and vim.fn.executable(candidate) == 1 then return candidate end
end

local function system_clangd()
  local direct = first_executable { "clangd", "clangd.exe" }
  if direct then return direct end

  local sibling = executable_sibling(vim.fn.exepath "clang++", "clangd.exe")
    or executable_sibling(vim.fn.exepath "clang-cl", "clangd.exe")
    or executable_sibling(vim.fn.exepath "clang", "clangd.exe")
  if sibling then return sibling end
end

local function mason_clangd()
  local patterns = {
    vim.fs.joinpath(vim.fn.stdpath "data", "mason", "packages", "clangd", "*", "bin", "clangd.exe"),
    vim.fs.joinpath(vim.fn.stdpath "data", "mason", "packages", "clangd", "*", "bin", "clangd"),
  }

  for _, pattern in ipairs(patterns) do
    local matches = vim.fn.glob(pattern, false, true)
    local path = normalize(matches[1])
    if path then return path end
  end
end

local function unique(list)
  local seen = {}
  local result = {}
  for _, item in ipairs(list) do
    if item and not seen[item] then
      seen[item] = true
      table.insert(result, item)
    end
  end
  return result
end

local function is_windows() return vim.fn.has "win32" == 1 or vim.fn.has "win64" == 1 end

-- Clangd's fallback command on Windows targets MSVC by default.  When a MinGW
-- toolchain is available, target its GNU triple instead so standalone C/C++
-- files see POSIX headers (pthread.h, unistd.h, ...) and libstdc++.
-- On Linux (including WSL) clangd already probes the native toolchain.
local function windows_mingw_target()
  if not is_windows() then return nil end
  if not first_executable { "g++", "x86_64-w64-mingw32-g++", "aarch64-w64-mingw32-g++" } then return nil end

  local machine = (vim.uv.os_uname().machine or ""):lower()
  if machine:find "arm64" or machine:find "aarch64" then return "aarch64-w64-windows-gnu" end
  if vim.fn.has "win64" ~= 1 then return "i686-w64-windows-gnu" end
  return "x86_64-w64-windows-gnu"
end

local function fallback_flags()
  local flags = { "-std=c++23", "-xc++" }
  local target = windows_mingw_target()
  if target then table.insert(flags, 1, "--target=" .. target) end
  return flags
end

local FALLBACK_FLAGS = fallback_flags()

local function build_cmd()
  local clangd = system_clangd() or mason_clangd() or "clangd"
  local drivers = unique {
    normalize(vim.fn.exepath "clang++"),
    normalize(vim.fn.exepath "clang-cl"),
    normalize(vim.fn.exepath "clang"),
    normalize(vim.fn.exepath "cl"),
    normalize(vim.fn.exepath "g++"),
    normalize(vim.fn.exepath "gcc"),
  }

  local cmd = {
    clangd,
    "--background-index",
    "--clang-tidy",
    "--completion-style=detailed",
    "--header-insertion=iwyu",
    "--pch-storage=memory",
  }

  if #drivers > 0 then table.insert(cmd, "--query-driver=" .. table.concat(drivers, ",")) end

  return cmd
end

return {
  name = "clangd",
  ensure_installed = true,
  config = {
    cmd = function(dispatchers, config)
      return vim.lsp.rpc.start(build_cmd(), dispatchers, {
        cwd = config.cmd_cwd,
        env = config.cmd_env,
        detached = config.detached,
      })
    end,
    capabilities = {
      offsetEncoding = { "utf-8" },
    },
    filetypes = { "c", "cpp", "objc", "objcpp", "cuda" },
    root_markers = {
      "compile_commands.json",
      "compile_flags.txt",
      ".clangd",
      "CMakeLists.txt",
      "meson.build",
      ".git",
    },
    init_options = {
      clangdFileStatus = true,
      fallbackFlags = FALLBACK_FLAGS,
    },
  },
}
