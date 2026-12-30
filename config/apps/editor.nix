# Neovim, wrapped with its colorscheme and config.
{
  pkgs,
  lib,
  wrappers,
  theme,
  username,
  ...
}:
let
  # each entry is one `hi` command applied to every group in `groups`; colours
  # are named by role, anything else is passed through (NONE)
  colour = c: if builtins.hasAttr c theme.roles then "#${theme.roles.${c}}" else c;
  renderHighlight =
    h:
    let
      attrs =
        lib.optional (h ? fg) "guifg=${colour h.fg}"
        ++ lib.optional (h ? bg) "guibg=${colour h.bg}"
        ++ lib.optional (h ? gui) "gui=${h.gui}";
    in
    map (g: "vim.cmd('hi ${g} ${lib.concatStringsSep " " attrs}')") h.groups;

  highlights = [
    {
      groups = [
        "Normal"
        "NormalFloat"
        "StatusLine"
        "StatusLineNC"
        "WinBar"
        "WinBarNC"
      ];
      fg = "foreground";
      bg = "NONE";
      gui = "NONE";
    }
    {
      groups = [
        "NonText"
        "LineNr"
        "WinBarFilename"
      ];
      fg = "dim";
    }
    {
      groups = [
        "Visual"
        "ColorColumn"
      ];
      bg = "surface";
    }
    {
      groups = [
        "CursorLine"
        "CursorLineSign"
      ];
      bg = "NONE";
    }
    {
      groups = [ "CursorLineNr" ];
      fg = "accent";
      bg = "NONE";
      gui = "bold";
    }
    {
      groups = [
        "FloatBorder"
        "FloatTitle"
        "FloatFooter"
        "PmenuBorder"
      ];
      fg = "NONE";
      bg = "NONE";
    }
    {
      groups = [ "Directory" ];
      fg = "NONE";
      bg = "NONE";
      gui = "bold";
    }
    {
      groups = [ "Pmenu" ];
      fg = "foreground";
      bg = "NONE";
      gui = "NONE";
    }
    {
      groups = [ "PmenuSel" ];
      fg = "background";
      bg = "foreground";
      gui = "NONE";
    }
    {
      groups = [ "PmenuSbar" ];
      bg = "NONE";
    }
    {
      groups = [ "PmenuThumb" ];
      bg = "foreground";
    }
    {
      groups = [ "MatchParen" ];
      fg = "accent";
      bg = "NONE";
      gui = "bold";
    }
    {
      groups = [ "Comment" ];
      fg = "accent";
    }
    {
      groups = [
        "String"
        "Character"
      ];
      fg = "string";
    }
    {
      groups = [
        "Number"
        "Float"
      ];
      fg = "number";
    }
    {
      groups = [
        "Boolean"
        "Constant"
      ];
      fg = "constant";
    }
    {
      groups = [
        "Identifier"
        "Function"
        "Type"
      ];
      fg = "identifier";
    }
    {
      groups = [
        "Statement"
        "Conditional"
        "Repeat"
        "Label"
        "Keyword"
        "Exception"
        "PreProc"
        "Include"
        "Define"
        "Macro"
        "PreCondit"
        "StorageClass"
        "Structure"
        "Typedef"
      ];
      fg = "keyword";
      gui = "bold";
    }
    {
      groups = [ "Operator" ];
      fg = "operator";
    }
    {
      groups = [
        "Special"
        "SpecialChar"
        "Tag"
        "Delimiter"
        "SpecialComment"
        "Debug"
      ];
      fg = "special";
    }
    {
      groups = [ "Error" ];
      fg = "error";
      bg = "NONE";
    }
    {
      groups = [
        "Added"
      ];
      fg = "added";
    }
    {
      groups = [
        "Changed"
      ];
      fg = "changed";
    }
    {
      groups = [
        "Removed"
      ];
      fg = "removed";
    }
    {
      groups = [ "Todo" ];
      fg = "background";
      bg = "accent";
      gui = "NONE";
    }
    {
      groups = [ "DiagnosticUnderlineWarn" ];
      gui = "underline";
    }
  ];

  colorscheme = pkgs.writeTextFile {
    name = "myscheme.lua";
    destination = "/nvim/colors/myscheme.lua";
    text = ''
      vim.o.background = "dark"

      ${lib.concatStringsSep "\n" (lib.concatMap renderHighlight highlights)}

      vim.cmd('hi link DiagnosticUnnecessary DiagnosticUnderlineWarn')
    '';
  };

  init = pkgs.writeText "nvim-init.lua" ''
    -- general editor stuff 

    vim.opt.number = true
    vim.opt.numberwidth = 6

    vim.opt.runtimepath:prepend('${colorscheme}/nvim')
    vim.cmd('colorscheme myscheme')
    vim.opt.cursorline  = true

    vim.opt.textwidth  = 0
    vim.opt.wrap       = true
    vim.opt.linebreak  = true
    vim.opt.wrapmargin = 0

    -- ftplugins (markdown's included) set their own formatoptions on FileType,
    -- so disabling hard wrap has to happen after that, on every FileType event
    vim.api.nvim_create_autocmd('FileType', {
      pattern = '*',
      callback = function()
        vim.opt_local.formatoptions:remove { "t", "c" }
      end,
    })

    -- use system clipboard instead of vim's clipboard for everything
    vim.opt.clipboard = "unnamedplus"

    vim.opt.completeopt = { "menuone", "noselect", "popup" }

    vim.o.winborder = "rounded"
    vim.o.pumborder = "rounded"

    -- the status line is the winbar, and the cmdline is drawn over the left of
    -- the top row, up to the right-aligned part of the top-right winbar, so the
    -- two share one row at the top of the screen

    -- with cmdheight=0 there is nowhere for showmode and showcmd to go, so the
    -- current window's winbar shows them
    local function is_current()
      -- g:statusline_winid is unset for the winbar; actual_curwin is the real
      -- current window while the evaluated one is made current
      return tonumber(vim.g.actual_curwin) == vim.api.nvim_get_current_win()
    end
    local modes = { i = "INSERT", R = "REPLACE", v = "VISUAL", V = "VISUAL LINE", ["\22"] = "VISUAL BLOCK" }
    function _G.winbar_mode()
      local mode = modes[vim.api.nvim_get_mode().mode:sub(1, 1)]
      return mode and is_current() and "-- " .. mode .. " -- " or ""
    end
    local showcmd = ""
    -- showcmd is at most 10 columns; padding it to that keeps the ruler still
    -- while it grows. The padding is done here because an item that evaluates
    -- to "" is dropped along with its minimum width.
    function _G.winbar_showcmd()
      return ("%-10s"):format(is_current() and showcmd or "")
    end
    -- the ruler is left-aligned so the filename beside it stays put as it grows
    local winbar_right = "%<%#WinBarFilename#%f %h%m%r%*  %-9(%l,%c%V%)  %{v:lua.winbar_showcmd()} %P"
    vim.opt.winbar = "%{v:lua.winbar_mode()}%=" .. winbar_right
    local function cmdline_width()
      local top_right, pos
      for _, win in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
        if vim.api.nvim_win_get_config(win).relative == "" then
          local p = vim.api.nvim_win_get_position(win)
          if not pos or p[1] < pos[1] or (p[1] == pos[1] and p[2] > pos[2]) then
            top_right, pos = win, p
          end
        end
      end
      local right = vim.api.nvim_eval_statusline(winbar_right, {
        winid = top_right,
        use_winbar = true,
        maxwidth = vim.api.nvim_win_get_width(top_right),
      })
      -- one column keeps the cmdline off the filename
      return math.max(1, vim.o.columns - right.width - 1)
    end
    -- non-last windows always get a status line; it is only a separator now
    vim.opt.statusline = "%="
    vim.opt.fillchars:append { stl = "─", stlnc = "─" }
    vim.opt.laststatus = 0
    vim.opt.cmdheight = 0

    -- ui2 draws the cmdline and messages in floats; messages go to the
    -- ephemeral bottom-right one
    local ui2 = require('vim._core.ui2')
    ui2.enable({ msg = { targets = "msg" } })
    -- FileType fires whenever ui2 (re)creates the cmdline window
    vim.api.nvim_create_autocmd('FileType', {
      pattern = 'cmd',
      callback = function()
        vim.api.nvim_win_set_config(ui2.wins.cmd, { relative = 'editor', row = 0, col = 0 })
      end,
    })
    -- ui2.cmd and ui2.msg are nil when there is no UI to enable it for
    if ui2.cmd then
      local cmdline_show = ui2.cmd.cmdline_show
      ui2.cmd.cmdline_show = function(...)
        -- before cmdline_show, which sizes the window's height from its width
        vim.api.nvim_win_set_config(ui2.wins.cmd, { width = cmdline_width() })
        cmdline_show(...)
        -- ui2 highlights the cmdline as vimscript
        vim.api.nvim_buf_clear_namespace(ui2.bufs.cmd, ui2.ns, 0, -1)
      end
      -- ui2's win_config, shared by cmdline_show and cmdline_hide, raises
      -- cmdheight to the cmdline's height, which would blank the bottom row for
      -- nothing now the cmdline is at the top. Lowering it again afterwards
      -- isn't enough: the resize redraws the window without incsearch's match.
      local found
      for i = 1, math.huge do
        local name = debug.getupvalue(cmdline_show, i)
        if name == nil then break end
        if name == 'win_config' then
          found = debug.setupvalue(cmdline_show, i, function(win, hide, height)
            if ui2.cmdheight == 0 and vim.api.nvim_win_get_config(win).hide ~= hide then
              vim.api.nvim_win_set_config(win, { hide = hide, height = not hide and height or nil })
            elseif vim.api.nvim_win_get_height(win) ~= height then
              vim.api.nvim_win_set_height(win, height)
            end
            local wmnumode = ui2.cmd.dialog and vim.fn.pumvisible() == 0 and vim.fn.wildmenumode() or 0
            if ui2.cmd.wmnumode ~= wmnumode then
              ui2.cmd.wmnumode = wmnumode
              ui2.msg.set_pos()
            end
          end)
          break
        end
      end
      assert(found, "ui2's cmdline no longer has a win_config to replace")
      local msg_showcmd = ui2.msg.msg_showcmd
      ui2.msg.msg_showcmd = function(content)
        msg_showcmd(content)
        showcmd = content[1] and content[1][2] or ""
        vim.api.nvim__redraw({ winbar = true })
      end
    end

    vim.cmd('autocmd FileType help lua vim.treesitter.stop()')
    vim.cmd('autocmd FileType query lua vim.treesitter.stop()')
    vim.cmd('autocmd FileType lua lua vim.treesitter.stop()')

    vim.cmd('hi link LuaTable NONE')
    vim.cmd('hi link nixInterpolationParam NONE')
    vim.cmd('hi link nixStringDelimiter String')
    vim.cmd('hi link kdlNode Identifier')
    vim.cmd('hi link fishVariable Identifier')
    vim.cmd('hi link fishSemicolon Operator')
    vim.cmd('hi link zigVarDecl Keyword')

    vim.cmd('autocmd FileType fish set iskeyword=@,48-57,_,192-255')

    -- replumb's text quasiquoter, [text|…|], is a string; its #{…} splices are code. Neovim
    -- loads Haskell's syntax after FileType's handlers run, so these go in once it has
    vim.api.nvim_create_autocmd({ 'FileType', 'Syntax' }, {
      pattern = 'haskell',
      callback = function()
        vim.schedule(function()
          vim.cmd([[syn region haskellTextQuote start="\[text|" end="|\]" contains=haskellTextSplice]])
          vim.cmd([[syn region haskellTextSplice matchgroup=Special start="#{" end="}" contained contains=TOP]])
          vim.cmd('hi link haskellTextQuote String')
          -- a quote spans lines, so highlighting must start far enough back to see where it opened
          vim.cmd('syn sync minlines=300')
        end)
      end,
    })

    -- markdown's ftplugin also sets textwidth; hard wrap is handled by the FileType autocmd above
    vim.cmd('autocmd FileType markdown setlocal textwidth=0')

    -- mini.nvim

    require('mini.align').setup()
    require('mini.files').setup({
      mappings = {
        go_in = 'L',
        go_in_plus = "",
        go_out = 'H',
        go_out_plus = "",
      }
    })
    require('mini.icons').setup({ style = "ascii" })

    -- keybindings

    -- \mf: modify files
    vim.keymap.set('n', '<Leader>mf', MiniFiles.open)
    vim.keymap.set('n', 'j', 'gj')
    vim.keymap.set('n', 'k', 'gk')
    vim.keymap.set('n', 'W', 'b')
    vim.keymap.set('n', 'E', 'ge')
    vim.keymap.set({ 'n', 'x', 'o' }, ',', ':')
    vim.keymap.set({ 'n', 'x', 'o' }, ':', ',')

    -- the quickfix list: ]q and [q step through it
    vim.keymap.set('n', ']q', ':cnext<CR>')
    vim.keymap.set('n', '[q', ':cprev<CR>')

    vim.keymap.set('n', '<C-q>', ':bdel<CR>')
    vim.keymap.set('n', '<C-n>', ':bn<CR>')
    vim.keymap.set('n', '<C-p>', ':bp<CR>')

    -- tabul8tion

    vim.opt.tabstop = 4
    vim.opt.shiftwidth = 0 -- match tabstop
    vim.opt.autoindent = true
    vim.opt.expandtab = true

    local function ft_tabs(n, filetypes)
      for i, filetype in ipairs(filetypes) do
        local f
        if filetype == 'inform7' or filetype == 'c' then
          f = function(ev)
            vim.opt_local.expandtab = false
            vim.opt_local.tabstop = n
          end
        else
          f = function(ev)
            vim.opt_local.expandtab = true
            vim.opt_local.tabstop = n
          end
        end

        vim.api.nvim_create_autocmd(
          "Filetype",
          {
            pattern = filetype,
            callback = f
          }
        )
      end
    end

    ft_tabs(2, {
      'lua',
      'css',
      'html',
      'php',
      'yaml',
      'tex',
      'ebnf',
      'fish',
      'norg',
      'nix',
      'inform7',
    })

    ft_tabs(4, {
      'rust',
      'python',
      'c',
      'haskell',
    })
  '';
in
{
  neovim = wrappers.lib.wrapPackage {
    inherit pkgs;
    package = pkgs.neovim.override {
      configure = {
        packages."${username}-neovim" = with pkgs.vimPlugins; {
          start = [
            mini-nvim
          ];
        };
      };
    };
    flags."-u" = "${init}";
  };
}
