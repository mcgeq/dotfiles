# User 覆盖契约

`user/` 是共享配置与本机私有配置之间的稳定边界，按固定顺序加载：

1. `user/config.vim` — 在 `config/layers/` 与 `autoload/mcge/layer/` **之前**加载。
   通过 `g:SetModuleOverrides()` / `g:SetModuleOverride()` 覆盖各层默认配置，
   并兼容转发 `local/module_overrides.vim`。
2. `user/keymaps.vim` — 在 `config/mapping/*.vim` **之后**、`local/` **之前**加载。
   用于追加个人快捷键；推荐沿用 `g:MapMany()` / `g:CmdMapMany()` 注册表。

层配置数据位于 `config/layers/<id>.vim`，初始化实现位于 `autoload/mcge/layer/<id>.vim`，
入口函数为 `mcge#layer#<id>#Init()`。`<id>` 与 `g:MarkModuleLoaded('<id>')` 的 module_id 一致。

`local/` 保持私有、不提交，适合放机器相关的环境变量、临时映射与最终微调。
