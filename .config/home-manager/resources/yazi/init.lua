local bookmarks = {}
local path_sep = package.config:sub(1, 1)
local home_path = os.getenv("HOME")

local user_dirs = {
  { tag = "desktop", var = "XDG_DESKTOP_DIR", key = "s" },
  { tag = "documents", var = "XDG_DOCUMENTS_DIR", key = "d" },
  { tag = "downloads", var = "XDG_DOWNLOAD_DIR", key = "w" },
  { tag = "music", var = "XDG_MUSIC_DIR", key = "m" },
  { tag = "pictures", var = "XDG_PICTURES_DIR", key = "p" },
  { tag = "public", var = "XDG_PUBLICSHARE_DIR", key = "u" },
  { tag = "templates", var = "XDG_TEMPLATES_DIR", key = "t" },
  { tag = "videos", var = "XDG_VIDEOS_DIR", key = "v" },
}

table.insert(bookmarks, {
  tag = "home",
  path = home_path .. path_sep,
  key = "h",
})

local seen = { [home_path] = true }

for _, d in ipairs(user_dirs) do
  local dir = os.getenv(d.var)
  if dir and dir ~= "" and not seen[dir] then
    seen[dir] = true
    table.insert(bookmarks, {
      tag = d.tag,
      path = dir .. path_sep,
      key = d.key,
    })
  end
end

require("yamb"):setup {
  -- Optional, the path ending with path seperator represents folder.
  bookmarks = bookmarks,
  -- Optional, recieve notification everytime you jump.
  jump_notify = true,
  -- Optional, the cli of fzf.
  cli = "fzf",
  -- Optional, a string used for randomly generating keys, where the preceding characters have higher priority.
  keys = "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ",
  -- Optional, the path of bookmarks
  path = os.getenv("HOME") .. "/.config/yazi/bookmark",
}
