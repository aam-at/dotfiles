_atuin() {
  local i cur prev opts cmd
  COMPREPLY=()
  if [[ "${BASH_VERSINFO[0]}" -ge 4 ]]; then
    cur="$2"
  else
    cur="${COMP_WORDS[COMP_CWORD]}"
  fi
  prev="$3"
  cmd=""
  opts=""

  for i in "${COMP_WORDS[@]:0:COMP_CWORD}"; do
    case "${cmd},${i}" in
    ",$1")
      cmd="atuin"
      ;;
    atuin,__internal)
      cmd="atuin__subcmd____internal"
      ;;
    atuin,__internal_)
      cmd="atuin__subcmd____internal_"
      ;;
    atuin,account)
      cmd="atuin__subcmd__account"
      ;;
    atuin,ai)
      cmd="atuin__subcmd__ai"
      ;;
    atuin,config)
      cmd="atuin__subcmd__config"
      ;;
    atuin,contributors)
      cmd="atuin__subcmd__contributors"
      ;;
    atuin,daemon)
      cmd="atuin__subcmd__daemon"
      ;;
    atuin,default-config)
      cmd="atuin__subcmd__default__subcmd__config"
      ;;
    atuin,desktop-capture)
      cmd="atuin__subcmd__desktop__subcmd__capture"
      ;;
    atuin,doctor)
      cmd="atuin__subcmd__doctor"
      ;;
    atuin,dotfiles)
      cmd="atuin__subcmd__dotfiles"
      ;;
    atuin,gen-completions)
      cmd="atuin__subcmd__gen__subcmd__completions"
      ;;
    atuin,gen-reference)
      cmd="atuin__subcmd__gen__subcmd__reference"
      ;;
    atuin,help)
      cmd="atuin__subcmd__help"
      ;;
    atuin,history)
      cmd="atuin__subcmd__history"
      ;;
    atuin,hook)
      cmd="atuin__subcmd__hook"
      ;;
    atuin,hub)
      cmd="atuin__subcmd__hub"
      ;;
    atuin,import)
      cmd="atuin__subcmd__import"
      ;;
    atuin,info)
      cmd="atuin__subcmd__info"
      ;;
    atuin,init)
      cmd="atuin__subcmd__init"
      ;;
    atuin,interrupt)
      cmd="atuin__subcmd__interrupt"
      ;;
    atuin,key)
      cmd="atuin__subcmd__key"
      ;;
    atuin,kv)
      cmd="atuin__subcmd__kv"
      ;;
    atuin,login)
      cmd="atuin__subcmd__login"
      ;;
    atuin,logout)
      cmd="atuin__subcmd__logout"
      ;;
    atuin,mcp)
      cmd="atuin__subcmd__mcp"
      ;;
    atuin,output)
      cmd="atuin__subcmd__output"
      ;;
    atuin,pty-proxy)
      cmd="atuin__subcmd__pty__subcmd__proxy"
      ;;
    atuin,register)
      cmd="atuin__subcmd__register"
      ;;
    atuin,resume)
      cmd="atuin__subcmd__resume"
      ;;
    atuin,scripts)
      cmd="atuin__subcmd__scripts"
      ;;
    atuin,search)
      cmd="atuin__subcmd__search"
      ;;
    atuin,setup)
      cmd="atuin__subcmd__setup"
      ;;
    atuin,stats)
      cmd="atuin__subcmd__stats"
      ;;
    atuin,status)
      cmd="atuin__subcmd__status"
      ;;
    atuin,store)
      cmd="atuin__subcmd__store"
      ;;
    atuin,sync)
      cmd="atuin__subcmd__sync"
      ;;
    atuin,threads)
      cmd="atuin__subcmd__threads"
      ;;
    atuin,trick-or-treat)
      cmd="atuin__subcmd__trick__subcmd__or__subcmd__treat"
      ;;
    atuin,update)
      cmd="atuin__subcmd__update"
      ;;
    atuin,uuid)
      cmd="atuin__subcmd__uuid"
      ;;
    atuin,workspace)
      cmd="atuin__subcmd__workspace"
      ;;
    atuin,wrapped)
      cmd="atuin__subcmd__wrapped"
      ;;
    atuin,wrapped-gfx)
      cmd="atuin__subcmd__wrapped__subcmd__gfx"
      ;;
    atuin__subcmd____internal,persist-clipboard)
      cmd="atuin__subcmd____internal__subcmd__persist__subcmd__clipboard"
      ;;
    atuin__subcmd____internal,prepare-search-index)
      cmd="atuin__subcmd____internal__subcmd__prepare__subcmd__search__subcmd__index"
      ;;
    atuin__subcmd____internal,print-exe)
      cmd="atuin__subcmd____internal__subcmd__print__subcmd__exe"
      ;;
    atuin__subcmd____internal,pty-proxy-active)
      cmd="atuin__subcmd____internal__subcmd__pty__subcmd__proxy__subcmd__active"
      ;;
    atuin__subcmd__account,change-password)
      cmd="atuin__subcmd__account__subcmd__change__subcmd__password"
      ;;
    atuin__subcmd__account,delete)
      cmd="atuin__subcmd__account__subcmd__delete"
      ;;
    atuin__subcmd__account,help)
      cmd="atuin__subcmd__account__subcmd__help"
      ;;
    atuin__subcmd__account,link)
      cmd="atuin__subcmd__account__subcmd__link"
      ;;
    atuin__subcmd__account,login)
      cmd="atuin__subcmd__account__subcmd__login"
      ;;
    atuin__subcmd__account,logout)
      cmd="atuin__subcmd__account__subcmd__logout"
      ;;
    atuin__subcmd__account,register)
      cmd="atuin__subcmd__account__subcmd__register"
      ;;
    atuin__subcmd__account__subcmd__help,change-password)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__change__subcmd__password"
      ;;
    atuin__subcmd__account__subcmd__help,delete)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__delete"
      ;;
    atuin__subcmd__account__subcmd__help,help)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__account__subcmd__help,link)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__link"
      ;;
    atuin__subcmd__account__subcmd__help,login)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__login"
      ;;
    atuin__subcmd__account__subcmd__help,logout)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__logout"
      ;;
    atuin__subcmd__account__subcmd__help,register)
      cmd="atuin__subcmd__account__subcmd__help__subcmd__register"
      ;;
    atuin__subcmd__ai,help)
      cmd="atuin__subcmd__ai__subcmd__help"
      ;;
    atuin__subcmd__ai,init)
      cmd="atuin__subcmd__ai__subcmd__init"
      ;;
    atuin__subcmd__ai,inline)
      cmd="atuin__subcmd__ai__subcmd__inline"
      ;;
    atuin__subcmd__ai,resume)
      cmd="atuin__subcmd__ai__subcmd__resume"
      ;;
    atuin__subcmd__ai,session)
      cmd="atuin__subcmd__ai__subcmd__session"
      ;;
    atuin__subcmd__ai__subcmd__help,help)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__ai__subcmd__help,init)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__init"
      ;;
    atuin__subcmd__ai__subcmd__help,inline)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__inline"
      ;;
    atuin__subcmd__ai__subcmd__help,resume)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__resume"
      ;;
    atuin__subcmd__ai__subcmd__help,session)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,enable)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__enable"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,import)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__import"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,list)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__list"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,push)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__push"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,resume)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__resume"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,search)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__search"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,show)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__show"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,status)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__status"
      ;;
    atuin__subcmd__ai__subcmd__help__subcmd__session,tail)
      cmd="atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__tail"
      ;;
    atuin__subcmd__ai__subcmd__session,enable)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__enable"
      ;;
    atuin__subcmd__ai__subcmd__session,help)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help"
      ;;
    atuin__subcmd__ai__subcmd__session,import)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__import"
      ;;
    atuin__subcmd__ai__subcmd__session,list)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__list"
      ;;
    atuin__subcmd__ai__subcmd__session,push)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__push"
      ;;
    atuin__subcmd__ai__subcmd__session,resume)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__resume"
      ;;
    atuin__subcmd__ai__subcmd__session,search)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__search"
      ;;
    atuin__subcmd__ai__subcmd__session,show)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__show"
      ;;
    atuin__subcmd__ai__subcmd__session,status)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__status"
      ;;
    atuin__subcmd__ai__subcmd__session,tail)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__tail"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,enable)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__enable"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,help)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,import)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__import"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,list)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,push)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__push"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,resume)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__resume"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,search)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__search"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,show)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__show"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,status)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__ai__subcmd__session__subcmd__help,tail)
      cmd="atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__tail"
      ;;
    atuin__subcmd__config,check)
      cmd="atuin__subcmd__config__subcmd__check"
      ;;
    atuin__subcmd__config,disable)
      cmd="atuin__subcmd__config__subcmd__disable"
      ;;
    atuin__subcmd__config,enable)
      cmd="atuin__subcmd__config__subcmd__enable"
      ;;
    atuin__subcmd__config,get)
      cmd="atuin__subcmd__config__subcmd__get"
      ;;
    atuin__subcmd__config,help)
      cmd="atuin__subcmd__config__subcmd__help"
      ;;
    atuin__subcmd__config,print)
      cmd="atuin__subcmd__config__subcmd__print"
      ;;
    atuin__subcmd__config,set)
      cmd="atuin__subcmd__config__subcmd__set"
      ;;
    atuin__subcmd__config,types)
      cmd="atuin__subcmd__config__subcmd__types"
      ;;
    atuin__subcmd__config__subcmd__help,check)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__check"
      ;;
    atuin__subcmd__config__subcmd__help,disable)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__disable"
      ;;
    atuin__subcmd__config__subcmd__help,enable)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__enable"
      ;;
    atuin__subcmd__config__subcmd__help,get)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__get"
      ;;
    atuin__subcmd__config__subcmd__help,help)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__config__subcmd__help,print)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__print"
      ;;
    atuin__subcmd__config__subcmd__help,set)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__set"
      ;;
    atuin__subcmd__config__subcmd__help,types)
      cmd="atuin__subcmd__config__subcmd__help__subcmd__types"
      ;;
    atuin__subcmd__daemon,help)
      cmd="atuin__subcmd__daemon__subcmd__help"
      ;;
    atuin__subcmd__daemon,restart)
      cmd="atuin__subcmd__daemon__subcmd__restart"
      ;;
    atuin__subcmd__daemon,start)
      cmd="atuin__subcmd__daemon__subcmd__start"
      ;;
    atuin__subcmd__daemon,status)
      cmd="atuin__subcmd__daemon__subcmd__status"
      ;;
    atuin__subcmd__daemon,stop)
      cmd="atuin__subcmd__daemon__subcmd__stop"
      ;;
    atuin__subcmd__daemon__subcmd__help,help)
      cmd="atuin__subcmd__daemon__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__daemon__subcmd__help,restart)
      cmd="atuin__subcmd__daemon__subcmd__help__subcmd__restart"
      ;;
    atuin__subcmd__daemon__subcmd__help,start)
      cmd="atuin__subcmd__daemon__subcmd__help__subcmd__start"
      ;;
    atuin__subcmd__daemon__subcmd__help,status)
      cmd="atuin__subcmd__daemon__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__daemon__subcmd__help,stop)
      cmd="atuin__subcmd__daemon__subcmd__help__subcmd__stop"
      ;;
    atuin__subcmd__desktop__subcmd__capture,apps)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__apps"
      ;;
    atuin__subcmd__desktop__subcmd__capture,delete)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__delete"
      ;;
    atuin__subcmd__desktop__subcmd__capture,doctor)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__doctor"
      ;;
    atuin__subcmd__desktop__subcmd__capture,help)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help"
      ;;
    atuin__subcmd__desktop__subcmd__capture,log)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__log"
      ;;
    atuin__subcmd__desktop__subcmd__capture,login)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__login"
      ;;
    atuin__subcmd__desktop__subcmd__capture,search)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__search"
      ;;
    atuin__subcmd__desktop__subcmd__capture,show)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__show"
      ;;
    atuin__subcmd__desktop__subcmd__capture,snapshots)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__snapshots"
      ;;
    atuin__subcmd__desktop__subcmd__capture,start)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__start"
      ;;
    atuin__subcmd__desktop__subcmd__capture,stats)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__stats"
      ;;
    atuin__subcmd__desktop__subcmd__capture,status)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__status"
      ;;
    atuin__subcmd__desktop__subcmd__capture,stop)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__stop"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,apps)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__apps"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,delete)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__delete"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,doctor)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__doctor"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,help)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,log)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__log"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,login)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__login"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,search)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__search"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,show)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__show"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,snapshots)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__snapshots"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,start)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__start"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,stats)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__stats"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,status)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__desktop__subcmd__capture__subcmd__help,stop)
      cmd="atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__stop"
      ;;
    atuin__subcmd__dotfiles,alias)
      cmd="atuin__subcmd__dotfiles__subcmd__alias"
      ;;
    atuin__subcmd__dotfiles,help)
      cmd="atuin__subcmd__dotfiles__subcmd__help"
      ;;
    atuin__subcmd__dotfiles,var)
      cmd="atuin__subcmd__dotfiles__subcmd__var"
      ;;
    atuin__subcmd__dotfiles__subcmd__alias,help)
      cmd="atuin__subcmd__dotfiles__subcmd__alias__subcmd__help"
      ;;
    atuin__subcmd__dotfiles__subcmd__alias,list)
      cmd="atuin__subcmd__dotfiles__subcmd__alias__subcmd__list"
      ;;
    atuin__subcmd__dotfiles__subcmd__alias__subcmd__help,help)
      cmd="atuin__subcmd__dotfiles__subcmd__alias__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__dotfiles__subcmd__alias__subcmd__help,list)
      cmd="atuin__subcmd__dotfiles__subcmd__alias__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__dotfiles__subcmd__help,alias)
      cmd="atuin__subcmd__dotfiles__subcmd__help__subcmd__alias"
      ;;
    atuin__subcmd__dotfiles__subcmd__help,help)
      cmd="atuin__subcmd__dotfiles__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__dotfiles__subcmd__help,var)
      cmd="atuin__subcmd__dotfiles__subcmd__help__subcmd__var"
      ;;
    atuin__subcmd__dotfiles__subcmd__help__subcmd__alias,list)
      cmd="atuin__subcmd__dotfiles__subcmd__help__subcmd__alias__subcmd__list"
      ;;
    atuin__subcmd__dotfiles__subcmd__help__subcmd__var,list)
      cmd="atuin__subcmd__dotfiles__subcmd__help__subcmd__var__subcmd__list"
      ;;
    atuin__subcmd__dotfiles__subcmd__var,help)
      cmd="atuin__subcmd__dotfiles__subcmd__var__subcmd__help"
      ;;
    atuin__subcmd__dotfiles__subcmd__var,list)
      cmd="atuin__subcmd__dotfiles__subcmd__var__subcmd__list"
      ;;
    atuin__subcmd__dotfiles__subcmd__var__subcmd__help,help)
      cmd="atuin__subcmd__dotfiles__subcmd__var__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__dotfiles__subcmd__var__subcmd__help,list)
      cmd="atuin__subcmd__dotfiles__subcmd__var__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__help,__internal)
      cmd="atuin__subcmd__help__subcmd____internal"
      ;;
    atuin__subcmd__help,__internal_)
      cmd="atuin__subcmd__help__subcmd____internal_"
      ;;
    atuin__subcmd__help,account)
      cmd="atuin__subcmd__help__subcmd__account"
      ;;
    atuin__subcmd__help,ai)
      cmd="atuin__subcmd__help__subcmd__ai"
      ;;
    atuin__subcmd__help,config)
      cmd="atuin__subcmd__help__subcmd__config"
      ;;
    atuin__subcmd__help,contributors)
      cmd="atuin__subcmd__help__subcmd__contributors"
      ;;
    atuin__subcmd__help,daemon)
      cmd="atuin__subcmd__help__subcmd__daemon"
      ;;
    atuin__subcmd__help,default-config)
      cmd="atuin__subcmd__help__subcmd__default__subcmd__config"
      ;;
    atuin__subcmd__help,desktop-capture)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture"
      ;;
    atuin__subcmd__help,doctor)
      cmd="atuin__subcmd__help__subcmd__doctor"
      ;;
    atuin__subcmd__help,dotfiles)
      cmd="atuin__subcmd__help__subcmd__dotfiles"
      ;;
    atuin__subcmd__help,gen-completions)
      cmd="atuin__subcmd__help__subcmd__gen__subcmd__completions"
      ;;
    atuin__subcmd__help,gen-reference)
      cmd="atuin__subcmd__help__subcmd__gen__subcmd__reference"
      ;;
    atuin__subcmd__help,help)
      cmd="atuin__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__help,history)
      cmd="atuin__subcmd__help__subcmd__history"
      ;;
    atuin__subcmd__help,hook)
      cmd="atuin__subcmd__help__subcmd__hook"
      ;;
    atuin__subcmd__help,hub)
      cmd="atuin__subcmd__help__subcmd__hub"
      ;;
    atuin__subcmd__help,import)
      cmd="atuin__subcmd__help__subcmd__import"
      ;;
    atuin__subcmd__help,info)
      cmd="atuin__subcmd__help__subcmd__info"
      ;;
    atuin__subcmd__help,init)
      cmd="atuin__subcmd__help__subcmd__init"
      ;;
    atuin__subcmd__help,interrupt)
      cmd="atuin__subcmd__help__subcmd__interrupt"
      ;;
    atuin__subcmd__help,key)
      cmd="atuin__subcmd__help__subcmd__key"
      ;;
    atuin__subcmd__help,kv)
      cmd="atuin__subcmd__help__subcmd__kv"
      ;;
    atuin__subcmd__help,login)
      cmd="atuin__subcmd__help__subcmd__login"
      ;;
    atuin__subcmd__help,logout)
      cmd="atuin__subcmd__help__subcmd__logout"
      ;;
    atuin__subcmd__help,mcp)
      cmd="atuin__subcmd__help__subcmd__mcp"
      ;;
    atuin__subcmd__help,output)
      cmd="atuin__subcmd__help__subcmd__output"
      ;;
    atuin__subcmd__help,pty-proxy)
      cmd="atuin__subcmd__help__subcmd__pty__subcmd__proxy"
      ;;
    atuin__subcmd__help,register)
      cmd="atuin__subcmd__help__subcmd__register"
      ;;
    atuin__subcmd__help,resume)
      cmd="atuin__subcmd__help__subcmd__resume"
      ;;
    atuin__subcmd__help,scripts)
      cmd="atuin__subcmd__help__subcmd__scripts"
      ;;
    atuin__subcmd__help,search)
      cmd="atuin__subcmd__help__subcmd__search"
      ;;
    atuin__subcmd__help,setup)
      cmd="atuin__subcmd__help__subcmd__setup"
      ;;
    atuin__subcmd__help,stats)
      cmd="atuin__subcmd__help__subcmd__stats"
      ;;
    atuin__subcmd__help,status)
      cmd="atuin__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__help,store)
      cmd="atuin__subcmd__help__subcmd__store"
      ;;
    atuin__subcmd__help,sync)
      cmd="atuin__subcmd__help__subcmd__sync"
      ;;
    atuin__subcmd__help,threads)
      cmd="atuin__subcmd__help__subcmd__threads"
      ;;
    atuin__subcmd__help,trick-or-treat)
      cmd="atuin__subcmd__help__subcmd__trick__subcmd__or__subcmd__treat"
      ;;
    atuin__subcmd__help,update)
      cmd="atuin__subcmd__help__subcmd__update"
      ;;
    atuin__subcmd__help,uuid)
      cmd="atuin__subcmd__help__subcmd__uuid"
      ;;
    atuin__subcmd__help,workspace)
      cmd="atuin__subcmd__help__subcmd__workspace"
      ;;
    atuin__subcmd__help,wrapped)
      cmd="atuin__subcmd__help__subcmd__wrapped"
      ;;
    atuin__subcmd__help,wrapped-gfx)
      cmd="atuin__subcmd__help__subcmd__wrapped__subcmd__gfx"
      ;;
    atuin__subcmd__help__subcmd____internal,persist-clipboard)
      cmd="atuin__subcmd__help__subcmd____internal__subcmd__persist__subcmd__clipboard"
      ;;
    atuin__subcmd__help__subcmd____internal,prepare-search-index)
      cmd="atuin__subcmd__help__subcmd____internal__subcmd__prepare__subcmd__search__subcmd__index"
      ;;
    atuin__subcmd__help__subcmd____internal,print-exe)
      cmd="atuin__subcmd__help__subcmd____internal__subcmd__print__subcmd__exe"
      ;;
    atuin__subcmd__help__subcmd____internal,pty-proxy-active)
      cmd="atuin__subcmd__help__subcmd____internal__subcmd__pty__subcmd__proxy__subcmd__active"
      ;;
    atuin__subcmd__help__subcmd__account,change-password)
      cmd="atuin__subcmd__help__subcmd__account__subcmd__change__subcmd__password"
      ;;
    atuin__subcmd__help__subcmd__account,delete)
      cmd="atuin__subcmd__help__subcmd__account__subcmd__delete"
      ;;
    atuin__subcmd__help__subcmd__account,link)
      cmd="atuin__subcmd__help__subcmd__account__subcmd__link"
      ;;
    atuin__subcmd__help__subcmd__account,login)
      cmd="atuin__subcmd__help__subcmd__account__subcmd__login"
      ;;
    atuin__subcmd__help__subcmd__account,logout)
      cmd="atuin__subcmd__help__subcmd__account__subcmd__logout"
      ;;
    atuin__subcmd__help__subcmd__account,register)
      cmd="atuin__subcmd__help__subcmd__account__subcmd__register"
      ;;
    atuin__subcmd__help__subcmd__ai,init)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__init"
      ;;
    atuin__subcmd__help__subcmd__ai,inline)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__inline"
      ;;
    atuin__subcmd__help__subcmd__ai,resume)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__resume"
      ;;
    atuin__subcmd__help__subcmd__ai,session)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,enable)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__enable"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,import)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__import"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,list)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,push)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__push"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,resume)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__resume"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,search)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__search"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,show)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__show"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,status)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__status"
      ;;
    atuin__subcmd__help__subcmd__ai__subcmd__session,tail)
      cmd="atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__tail"
      ;;
    atuin__subcmd__help__subcmd__config,check)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__check"
      ;;
    atuin__subcmd__help__subcmd__config,disable)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__disable"
      ;;
    atuin__subcmd__help__subcmd__config,enable)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__enable"
      ;;
    atuin__subcmd__help__subcmd__config,get)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__get"
      ;;
    atuin__subcmd__help__subcmd__config,print)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__print"
      ;;
    atuin__subcmd__help__subcmd__config,set)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__set"
      ;;
    atuin__subcmd__help__subcmd__config,types)
      cmd="atuin__subcmd__help__subcmd__config__subcmd__types"
      ;;
    atuin__subcmd__help__subcmd__daemon,restart)
      cmd="atuin__subcmd__help__subcmd__daemon__subcmd__restart"
      ;;
    atuin__subcmd__help__subcmd__daemon,start)
      cmd="atuin__subcmd__help__subcmd__daemon__subcmd__start"
      ;;
    atuin__subcmd__help__subcmd__daemon,status)
      cmd="atuin__subcmd__help__subcmd__daemon__subcmd__status"
      ;;
    atuin__subcmd__help__subcmd__daemon,stop)
      cmd="atuin__subcmd__help__subcmd__daemon__subcmd__stop"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,apps)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__apps"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,delete)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__delete"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,doctor)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__doctor"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,log)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__log"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,login)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__login"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,search)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__search"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,show)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__show"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,snapshots)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__snapshots"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,start)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__start"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,stats)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__stats"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,status)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__status"
      ;;
    atuin__subcmd__help__subcmd__desktop__subcmd__capture,stop)
      cmd="atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__stop"
      ;;
    atuin__subcmd__help__subcmd__dotfiles,alias)
      cmd="atuin__subcmd__help__subcmd__dotfiles__subcmd__alias"
      ;;
    atuin__subcmd__help__subcmd__dotfiles,var)
      cmd="atuin__subcmd__help__subcmd__dotfiles__subcmd__var"
      ;;
    atuin__subcmd__help__subcmd__dotfiles__subcmd__alias,list)
      cmd="atuin__subcmd__help__subcmd__dotfiles__subcmd__alias__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__dotfiles__subcmd__var,list)
      cmd="atuin__subcmd__help__subcmd__dotfiles__subcmd__var__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__history,dedup)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__dedup"
      ;;
    atuin__subcmd__help__subcmd__history,end)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__end"
      ;;
    atuin__subcmd__help__subcmd__history,init-store)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__init__subcmd__store"
      ;;
    atuin__subcmd__help__subcmd__history,last)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__last"
      ;;
    atuin__subcmd__help__subcmd__history,list)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__history,prune)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__prune"
      ;;
    atuin__subcmd__help__subcmd__history,start)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__start"
      ;;
    atuin__subcmd__help__subcmd__history,tail)
      cmd="atuin__subcmd__help__subcmd__history__subcmd__tail"
      ;;
    atuin__subcmd__help__subcmd__hook,install)
      cmd="atuin__subcmd__help__subcmd__hook__subcmd__install"
      ;;
    atuin__subcmd__help__subcmd__hub,label)
      cmd="atuin__subcmd__help__subcmd__hub__subcmd__label"
      ;;
    atuin__subcmd__help__subcmd__hub,share)
      cmd="atuin__subcmd__help__subcmd__hub__subcmd__share"
      ;;
    atuin__subcmd__help__subcmd__hub,unshare)
      cmd="atuin__subcmd__help__subcmd__hub__subcmd__unshare"
      ;;
    atuin__subcmd__help__subcmd__import,auto)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__auto"
      ;;
    atuin__subcmd__help__subcmd__import,bash)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__bash"
      ;;
    atuin__subcmd__help__subcmd__import,fish)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__fish"
      ;;
    atuin__subcmd__help__subcmd__import,mcfly)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__mcfly"
      ;;
    atuin__subcmd__help__subcmd__import,nu)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__nu"
      ;;
    atuin__subcmd__help__subcmd__import,nu-hist-db)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__nu__subcmd__hist__subcmd__db"
      ;;
    atuin__subcmd__help__subcmd__import,powershell)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__powershell"
      ;;
    atuin__subcmd__help__subcmd__import,replxx)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__replxx"
      ;;
    atuin__subcmd__help__subcmd__import,resh)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__resh"
      ;;
    atuin__subcmd__help__subcmd__import,xonsh)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__xonsh"
      ;;
    atuin__subcmd__help__subcmd__import,xonsh-sqlite)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__xonsh__subcmd__sqlite"
      ;;
    atuin__subcmd__help__subcmd__import,zsh)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__zsh"
      ;;
    atuin__subcmd__help__subcmd__import,zsh-hist-db)
      cmd="atuin__subcmd__help__subcmd__import__subcmd__zsh__subcmd__hist__subcmd__db"
      ;;
    atuin__subcmd__help__subcmd__interrupt,off)
      cmd="atuin__subcmd__help__subcmd__interrupt__subcmd__off"
      ;;
    atuin__subcmd__help__subcmd__interrupt,on)
      cmd="atuin__subcmd__help__subcmd__interrupt__subcmd__on"
      ;;
    atuin__subcmd__help__subcmd__interrupt,status)
      cmd="atuin__subcmd__help__subcmd__interrupt__subcmd__status"
      ;;
    atuin__subcmd__help__subcmd__kv,delete)
      cmd="atuin__subcmd__help__subcmd__kv__subcmd__delete"
      ;;
    atuin__subcmd__help__subcmd__kv,get)
      cmd="atuin__subcmd__help__subcmd__kv__subcmd__get"
      ;;
    atuin__subcmd__help__subcmd__kv,list)
      cmd="atuin__subcmd__help__subcmd__kv__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__kv,rebuild)
      cmd="atuin__subcmd__help__subcmd__kv__subcmd__rebuild"
      ;;
    atuin__subcmd__help__subcmd__kv,set)
      cmd="atuin__subcmd__help__subcmd__kv__subcmd__set"
      ;;
    atuin__subcmd__help__subcmd__mcp,install)
      cmd="atuin__subcmd__help__subcmd__mcp__subcmd__install"
      ;;
    atuin__subcmd__help__subcmd__mcp,serve-local)
      cmd="atuin__subcmd__help__subcmd__mcp__subcmd__serve__subcmd__local"
      ;;
    atuin__subcmd__help__subcmd__output,search)
      cmd="atuin__subcmd__help__subcmd__output__subcmd__search"
      ;;
    atuin__subcmd__help__subcmd__pty__subcmd__proxy,init)
      cmd="atuin__subcmd__help__subcmd__pty__subcmd__proxy__subcmd__init"
      ;;
    atuin__subcmd__help__subcmd__pty__subcmd__proxy,rex-reader)
      cmd="atuin__subcmd__help__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__reader"
      ;;
    atuin__subcmd__help__subcmd__pty__subcmd__proxy,rex-start)
      cmd="atuin__subcmd__help__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__start"
      ;;
    atuin__subcmd__help__subcmd__scripts,delete)
      cmd="atuin__subcmd__help__subcmd__scripts__subcmd__delete"
      ;;
    atuin__subcmd__help__subcmd__scripts,edit)
      cmd="atuin__subcmd__help__subcmd__scripts__subcmd__edit"
      ;;
    atuin__subcmd__help__subcmd__scripts,get)
      cmd="atuin__subcmd__help__subcmd__scripts__subcmd__get"
      ;;
    atuin__subcmd__help__subcmd__scripts,list)
      cmd="atuin__subcmd__help__subcmd__scripts__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__scripts,new)
      cmd="atuin__subcmd__help__subcmd__scripts__subcmd__new"
      ;;
    atuin__subcmd__help__subcmd__scripts,run)
      cmd="atuin__subcmd__help__subcmd__scripts__subcmd__run"
      ;;
    atuin__subcmd__help__subcmd__store,compact)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__compact"
      ;;
    atuin__subcmd__help__subcmd__store,pull)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__pull"
      ;;
    atuin__subcmd__help__subcmd__store,purge)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__purge"
      ;;
    atuin__subcmd__help__subcmd__store,push)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__push"
      ;;
    atuin__subcmd__help__subcmd__store,rebuild)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__rebuild"
      ;;
    atuin__subcmd__help__subcmd__store,rekey)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__rekey"
      ;;
    atuin__subcmd__help__subcmd__store,status)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__status"
      ;;
    atuin__subcmd__help__subcmd__store,verify)
      cmd="atuin__subcmd__help__subcmd__store__subcmd__verify"
      ;;
    atuin__subcmd__help__subcmd__threads,enable)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__enable"
      ;;
    atuin__subcmd__help__subcmd__threads,import)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__import"
      ;;
    atuin__subcmd__help__subcmd__threads,list)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__list"
      ;;
    atuin__subcmd__help__subcmd__threads,push)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__push"
      ;;
    atuin__subcmd__help__subcmd__threads,resume)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__resume"
      ;;
    atuin__subcmd__help__subcmd__threads,search)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__search"
      ;;
    atuin__subcmd__help__subcmd__threads,setup)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__setup"
      ;;
    atuin__subcmd__help__subcmd__threads,show)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__show"
      ;;
    atuin__subcmd__help__subcmd__threads,status)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__status"
      ;;
    atuin__subcmd__help__subcmd__threads,tail)
      cmd="atuin__subcmd__help__subcmd__threads__subcmd__tail"
      ;;
    atuin__subcmd__help__subcmd__workspace,init)
      cmd="atuin__subcmd__help__subcmd__workspace__subcmd__init"
      ;;
    atuin__subcmd__help__subcmd__workspace,org)
      cmd="atuin__subcmd__help__subcmd__workspace__subcmd__org"
      ;;
    atuin__subcmd__help__subcmd__wrapped__subcmd__gfx,play)
      cmd="atuin__subcmd__help__subcmd__wrapped__subcmd__gfx__subcmd__play"
      ;;
    atuin__subcmd__help__subcmd__wrapped__subcmd__gfx,probe)
      cmd="atuin__subcmd__help__subcmd__wrapped__subcmd__gfx__subcmd__probe"
      ;;
    atuin__subcmd__history,dedup)
      cmd="atuin__subcmd__history__subcmd__dedup"
      ;;
    atuin__subcmd__history,end)
      cmd="atuin__subcmd__history__subcmd__end"
      ;;
    atuin__subcmd__history,help)
      cmd="atuin__subcmd__history__subcmd__help"
      ;;
    atuin__subcmd__history,init-store)
      cmd="atuin__subcmd__history__subcmd__init__subcmd__store"
      ;;
    atuin__subcmd__history,last)
      cmd="atuin__subcmd__history__subcmd__last"
      ;;
    atuin__subcmd__history,list)
      cmd="atuin__subcmd__history__subcmd__list"
      ;;
    atuin__subcmd__history,prune)
      cmd="atuin__subcmd__history__subcmd__prune"
      ;;
    atuin__subcmd__history,start)
      cmd="atuin__subcmd__history__subcmd__start"
      ;;
    atuin__subcmd__history,tail)
      cmd="atuin__subcmd__history__subcmd__tail"
      ;;
    atuin__subcmd__history__subcmd__help,dedup)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__dedup"
      ;;
    atuin__subcmd__history__subcmd__help,end)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__end"
      ;;
    atuin__subcmd__history__subcmd__help,help)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__history__subcmd__help,init-store)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__init__subcmd__store"
      ;;
    atuin__subcmd__history__subcmd__help,last)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__last"
      ;;
    atuin__subcmd__history__subcmd__help,list)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__history__subcmd__help,prune)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__prune"
      ;;
    atuin__subcmd__history__subcmd__help,start)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__start"
      ;;
    atuin__subcmd__history__subcmd__help,tail)
      cmd="atuin__subcmd__history__subcmd__help__subcmd__tail"
      ;;
    atuin__subcmd__hook,help)
      cmd="atuin__subcmd__hook__subcmd__help"
      ;;
    atuin__subcmd__hook,install)
      cmd="atuin__subcmd__hook__subcmd__install"
      ;;
    atuin__subcmd__hook__subcmd__help,help)
      cmd="atuin__subcmd__hook__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__hook__subcmd__help,install)
      cmd="atuin__subcmd__hook__subcmd__help__subcmd__install"
      ;;
    atuin__subcmd__hub,help)
      cmd="atuin__subcmd__hub__subcmd__help"
      ;;
    atuin__subcmd__hub,label)
      cmd="atuin__subcmd__hub__subcmd__label"
      ;;
    atuin__subcmd__hub,share)
      cmd="atuin__subcmd__hub__subcmd__share"
      ;;
    atuin__subcmd__hub,unshare)
      cmd="atuin__subcmd__hub__subcmd__unshare"
      ;;
    atuin__subcmd__hub__subcmd__help,help)
      cmd="atuin__subcmd__hub__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__hub__subcmd__help,label)
      cmd="atuin__subcmd__hub__subcmd__help__subcmd__label"
      ;;
    atuin__subcmd__hub__subcmd__help,share)
      cmd="atuin__subcmd__hub__subcmd__help__subcmd__share"
      ;;
    atuin__subcmd__hub__subcmd__help,unshare)
      cmd="atuin__subcmd__hub__subcmd__help__subcmd__unshare"
      ;;
    atuin__subcmd__import,auto)
      cmd="atuin__subcmd__import__subcmd__auto"
      ;;
    atuin__subcmd__import,bash)
      cmd="atuin__subcmd__import__subcmd__bash"
      ;;
    atuin__subcmd__import,fish)
      cmd="atuin__subcmd__import__subcmd__fish"
      ;;
    atuin__subcmd__import,help)
      cmd="atuin__subcmd__import__subcmd__help"
      ;;
    atuin__subcmd__import,mcfly)
      cmd="atuin__subcmd__import__subcmd__mcfly"
      ;;
    atuin__subcmd__import,nu)
      cmd="atuin__subcmd__import__subcmd__nu"
      ;;
    atuin__subcmd__import,nu-hist-db)
      cmd="atuin__subcmd__import__subcmd__nu__subcmd__hist__subcmd__db"
      ;;
    atuin__subcmd__import,powershell)
      cmd="atuin__subcmd__import__subcmd__powershell"
      ;;
    atuin__subcmd__import,replxx)
      cmd="atuin__subcmd__import__subcmd__replxx"
      ;;
    atuin__subcmd__import,resh)
      cmd="atuin__subcmd__import__subcmd__resh"
      ;;
    atuin__subcmd__import,xonsh)
      cmd="atuin__subcmd__import__subcmd__xonsh"
      ;;
    atuin__subcmd__import,xonsh-sqlite)
      cmd="atuin__subcmd__import__subcmd__xonsh__subcmd__sqlite"
      ;;
    atuin__subcmd__import,zsh)
      cmd="atuin__subcmd__import__subcmd__zsh"
      ;;
    atuin__subcmd__import,zsh-hist-db)
      cmd="atuin__subcmd__import__subcmd__zsh__subcmd__hist__subcmd__db"
      ;;
    atuin__subcmd__import__subcmd__help,auto)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__auto"
      ;;
    atuin__subcmd__import__subcmd__help,bash)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__bash"
      ;;
    atuin__subcmd__import__subcmd__help,fish)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__fish"
      ;;
    atuin__subcmd__import__subcmd__help,help)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__import__subcmd__help,mcfly)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__mcfly"
      ;;
    atuin__subcmd__import__subcmd__help,nu)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__nu"
      ;;
    atuin__subcmd__import__subcmd__help,nu-hist-db)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__nu__subcmd__hist__subcmd__db"
      ;;
    atuin__subcmd__import__subcmd__help,powershell)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__powershell"
      ;;
    atuin__subcmd__import__subcmd__help,replxx)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__replxx"
      ;;
    atuin__subcmd__import__subcmd__help,resh)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__resh"
      ;;
    atuin__subcmd__import__subcmd__help,xonsh)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__xonsh"
      ;;
    atuin__subcmd__import__subcmd__help,xonsh-sqlite)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__xonsh__subcmd__sqlite"
      ;;
    atuin__subcmd__import__subcmd__help,zsh)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__zsh"
      ;;
    atuin__subcmd__import__subcmd__help,zsh-hist-db)
      cmd="atuin__subcmd__import__subcmd__help__subcmd__zsh__subcmd__hist__subcmd__db"
      ;;
    atuin__subcmd__interrupt,help)
      cmd="atuin__subcmd__interrupt__subcmd__help"
      ;;
    atuin__subcmd__interrupt,off)
      cmd="atuin__subcmd__interrupt__subcmd__off"
      ;;
    atuin__subcmd__interrupt,on)
      cmd="atuin__subcmd__interrupt__subcmd__on"
      ;;
    atuin__subcmd__interrupt,status)
      cmd="atuin__subcmd__interrupt__subcmd__status"
      ;;
    atuin__subcmd__interrupt__subcmd__help,help)
      cmd="atuin__subcmd__interrupt__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__interrupt__subcmd__help,off)
      cmd="atuin__subcmd__interrupt__subcmd__help__subcmd__off"
      ;;
    atuin__subcmd__interrupt__subcmd__help,on)
      cmd="atuin__subcmd__interrupt__subcmd__help__subcmd__on"
      ;;
    atuin__subcmd__interrupt__subcmd__help,status)
      cmd="atuin__subcmd__interrupt__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__kv,delete)
      cmd="atuin__subcmd__kv__subcmd__delete"
      ;;
    atuin__subcmd__kv,get)
      cmd="atuin__subcmd__kv__subcmd__get"
      ;;
    atuin__subcmd__kv,help)
      cmd="atuin__subcmd__kv__subcmd__help"
      ;;
    atuin__subcmd__kv,list)
      cmd="atuin__subcmd__kv__subcmd__list"
      ;;
    atuin__subcmd__kv,rebuild)
      cmd="atuin__subcmd__kv__subcmd__rebuild"
      ;;
    atuin__subcmd__kv,set)
      cmd="atuin__subcmd__kv__subcmd__set"
      ;;
    atuin__subcmd__kv__subcmd__help,delete)
      cmd="atuin__subcmd__kv__subcmd__help__subcmd__delete"
      ;;
    atuin__subcmd__kv__subcmd__help,get)
      cmd="atuin__subcmd__kv__subcmd__help__subcmd__get"
      ;;
    atuin__subcmd__kv__subcmd__help,help)
      cmd="atuin__subcmd__kv__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__kv__subcmd__help,list)
      cmd="atuin__subcmd__kv__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__kv__subcmd__help,rebuild)
      cmd="atuin__subcmd__kv__subcmd__help__subcmd__rebuild"
      ;;
    atuin__subcmd__kv__subcmd__help,set)
      cmd="atuin__subcmd__kv__subcmd__help__subcmd__set"
      ;;
    atuin__subcmd__mcp,help)
      cmd="atuin__subcmd__mcp__subcmd__help"
      ;;
    atuin__subcmd__mcp,install)
      cmd="atuin__subcmd__mcp__subcmd__install"
      ;;
    atuin__subcmd__mcp,serve-local)
      cmd="atuin__subcmd__mcp__subcmd__serve__subcmd__local"
      ;;
    atuin__subcmd__mcp__subcmd__help,help)
      cmd="atuin__subcmd__mcp__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__mcp__subcmd__help,install)
      cmd="atuin__subcmd__mcp__subcmd__help__subcmd__install"
      ;;
    atuin__subcmd__mcp__subcmd__help,serve-local)
      cmd="atuin__subcmd__mcp__subcmd__help__subcmd__serve__subcmd__local"
      ;;
    atuin__subcmd__output,help)
      cmd="atuin__subcmd__output__subcmd__help"
      ;;
    atuin__subcmd__output,search)
      cmd="atuin__subcmd__output__subcmd__search"
      ;;
    atuin__subcmd__output__subcmd__help,help)
      cmd="atuin__subcmd__output__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__output__subcmd__help,search)
      cmd="atuin__subcmd__output__subcmd__help__subcmd__search"
      ;;
    atuin__subcmd__pty__subcmd__proxy,help)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__help"
      ;;
    atuin__subcmd__pty__subcmd__proxy,init)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__init"
      ;;
    atuin__subcmd__pty__subcmd__proxy,rex-reader)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__reader"
      ;;
    atuin__subcmd__pty__subcmd__proxy,rex-start)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__start"
      ;;
    atuin__subcmd__pty__subcmd__proxy__subcmd__help,help)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__pty__subcmd__proxy__subcmd__help,init)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__init"
      ;;
    atuin__subcmd__pty__subcmd__proxy__subcmd__help,rex-reader)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__rex__subcmd__reader"
      ;;
    atuin__subcmd__pty__subcmd__proxy__subcmd__help,rex-start)
      cmd="atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__rex__subcmd__start"
      ;;
    atuin__subcmd__scripts,delete)
      cmd="atuin__subcmd__scripts__subcmd__delete"
      ;;
    atuin__subcmd__scripts,edit)
      cmd="atuin__subcmd__scripts__subcmd__edit"
      ;;
    atuin__subcmd__scripts,get)
      cmd="atuin__subcmd__scripts__subcmd__get"
      ;;
    atuin__subcmd__scripts,help)
      cmd="atuin__subcmd__scripts__subcmd__help"
      ;;
    atuin__subcmd__scripts,list)
      cmd="atuin__subcmd__scripts__subcmd__list"
      ;;
    atuin__subcmd__scripts,new)
      cmd="atuin__subcmd__scripts__subcmd__new"
      ;;
    atuin__subcmd__scripts,run)
      cmd="atuin__subcmd__scripts__subcmd__run"
      ;;
    atuin__subcmd__scripts__subcmd__help,delete)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__delete"
      ;;
    atuin__subcmd__scripts__subcmd__help,edit)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__edit"
      ;;
    atuin__subcmd__scripts__subcmd__help,get)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__get"
      ;;
    atuin__subcmd__scripts__subcmd__help,help)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__scripts__subcmd__help,list)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__scripts__subcmd__help,new)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__new"
      ;;
    atuin__subcmd__scripts__subcmd__help,run)
      cmd="atuin__subcmd__scripts__subcmd__help__subcmd__run"
      ;;
    atuin__subcmd__store,compact)
      cmd="atuin__subcmd__store__subcmd__compact"
      ;;
    atuin__subcmd__store,help)
      cmd="atuin__subcmd__store__subcmd__help"
      ;;
    atuin__subcmd__store,pull)
      cmd="atuin__subcmd__store__subcmd__pull"
      ;;
    atuin__subcmd__store,purge)
      cmd="atuin__subcmd__store__subcmd__purge"
      ;;
    atuin__subcmd__store,push)
      cmd="atuin__subcmd__store__subcmd__push"
      ;;
    atuin__subcmd__store,rebuild)
      cmd="atuin__subcmd__store__subcmd__rebuild"
      ;;
    atuin__subcmd__store,rekey)
      cmd="atuin__subcmd__store__subcmd__rekey"
      ;;
    atuin__subcmd__store,status)
      cmd="atuin__subcmd__store__subcmd__status"
      ;;
    atuin__subcmd__store,verify)
      cmd="atuin__subcmd__store__subcmd__verify"
      ;;
    atuin__subcmd__store__subcmd__help,compact)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__compact"
      ;;
    atuin__subcmd__store__subcmd__help,help)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__store__subcmd__help,pull)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__pull"
      ;;
    atuin__subcmd__store__subcmd__help,purge)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__purge"
      ;;
    atuin__subcmd__store__subcmd__help,push)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__push"
      ;;
    atuin__subcmd__store__subcmd__help,rebuild)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__rebuild"
      ;;
    atuin__subcmd__store__subcmd__help,rekey)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__rekey"
      ;;
    atuin__subcmd__store__subcmd__help,status)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__store__subcmd__help,verify)
      cmd="atuin__subcmd__store__subcmd__help__subcmd__verify"
      ;;
    atuin__subcmd__threads,enable)
      cmd="atuin__subcmd__threads__subcmd__enable"
      ;;
    atuin__subcmd__threads,help)
      cmd="atuin__subcmd__threads__subcmd__help"
      ;;
    atuin__subcmd__threads,import)
      cmd="atuin__subcmd__threads__subcmd__import"
      ;;
    atuin__subcmd__threads,list)
      cmd="atuin__subcmd__threads__subcmd__list"
      ;;
    atuin__subcmd__threads,push)
      cmd="atuin__subcmd__threads__subcmd__push"
      ;;
    atuin__subcmd__threads,resume)
      cmd="atuin__subcmd__threads__subcmd__resume"
      ;;
    atuin__subcmd__threads,search)
      cmd="atuin__subcmd__threads__subcmd__search"
      ;;
    atuin__subcmd__threads,setup)
      cmd="atuin__subcmd__threads__subcmd__setup"
      ;;
    atuin__subcmd__threads,show)
      cmd="atuin__subcmd__threads__subcmd__show"
      ;;
    atuin__subcmd__threads,status)
      cmd="atuin__subcmd__threads__subcmd__status"
      ;;
    atuin__subcmd__threads,tail)
      cmd="atuin__subcmd__threads__subcmd__tail"
      ;;
    atuin__subcmd__threads__subcmd__help,enable)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__enable"
      ;;
    atuin__subcmd__threads__subcmd__help,help)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__threads__subcmd__help,import)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__import"
      ;;
    atuin__subcmd__threads__subcmd__help,list)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__list"
      ;;
    atuin__subcmd__threads__subcmd__help,push)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__push"
      ;;
    atuin__subcmd__threads__subcmd__help,resume)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__resume"
      ;;
    atuin__subcmd__threads__subcmd__help,search)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__search"
      ;;
    atuin__subcmd__threads__subcmd__help,setup)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__setup"
      ;;
    atuin__subcmd__threads__subcmd__help,show)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__show"
      ;;
    atuin__subcmd__threads__subcmd__help,status)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__status"
      ;;
    atuin__subcmd__threads__subcmd__help,tail)
      cmd="atuin__subcmd__threads__subcmd__help__subcmd__tail"
      ;;
    atuin__subcmd__workspace,help)
      cmd="atuin__subcmd__workspace__subcmd__help"
      ;;
    atuin__subcmd__workspace,init)
      cmd="atuin__subcmd__workspace__subcmd__init"
      ;;
    atuin__subcmd__workspace,org)
      cmd="atuin__subcmd__workspace__subcmd__org"
      ;;
    atuin__subcmd__workspace__subcmd__help,help)
      cmd="atuin__subcmd__workspace__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__workspace__subcmd__help,init)
      cmd="atuin__subcmd__workspace__subcmd__help__subcmd__init"
      ;;
    atuin__subcmd__workspace__subcmd__help,org)
      cmd="atuin__subcmd__workspace__subcmd__help__subcmd__org"
      ;;
    atuin__subcmd__wrapped__subcmd__gfx,help)
      cmd="atuin__subcmd__wrapped__subcmd__gfx__subcmd__help"
      ;;
    atuin__subcmd__wrapped__subcmd__gfx,play)
      cmd="atuin__subcmd__wrapped__subcmd__gfx__subcmd__play"
      ;;
    atuin__subcmd__wrapped__subcmd__gfx,probe)
      cmd="atuin__subcmd__wrapped__subcmd__gfx__subcmd__probe"
      ;;
    atuin__subcmd__wrapped__subcmd__gfx__subcmd__help,help)
      cmd="atuin__subcmd__wrapped__subcmd__gfx__subcmd__help__subcmd__help"
      ;;
    atuin__subcmd__wrapped__subcmd__gfx__subcmd__help,play)
      cmd="atuin__subcmd__wrapped__subcmd__gfx__subcmd__help__subcmd__play"
      ;;
    atuin__subcmd__wrapped__subcmd__gfx__subcmd__help,probe)
      cmd="atuin__subcmd__wrapped__subcmd__gfx__subcmd__help__subcmd__probe"
      ;;
    *)
      ;;
    esac
  done

  case "${cmd}" in
  atuin)
    opts="-h -V --help --version search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 1 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd____internal)
    opts="prepare-search-index pty-proxy-active print-exe persist-clipboard"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd____internal_)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd____internal__subcmd__persist__subcmd__clipboard)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd____internal__subcmd__prepare__subcmd__search__subcmd__index)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd____internal__subcmd__print__subcmd__exe)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd____internal__subcmd__pty__subcmd__proxy__subcmd__active)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account)
    opts="-h --help login register logout delete change-password link help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__change__subcmd__password)
    opts="-c -n -t -h --current-password --new-password --totp-code --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --current-password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -c)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --new-password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --totp-code)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__delete)
    opts="-p -t -h --password --totp-code --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -p)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --totp-code)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help)
    opts="login register logout delete change-password link help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__change__subcmd__password)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__link)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__login)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__logout)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__help__subcmd__register)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__link)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__login)
    opts="-u -p -k -t -h --username --password --key --totp-code --reset-store --from-registration --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --username)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -u)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -p)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --key)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -k)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --totp-code)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__logout)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__account__subcmd__register)
    opts="-u -p -e -h --username --password --email --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --username)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -u)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -p)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --email)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -e)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai)
    opts="-h --help init inline session resume help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help)
    opts="init inline session resume help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__inline)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session)
    opts="list show status search tail import push resume enable"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__import)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__help__subcmd__session__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__init)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__inline)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__resume)
    opts="-h --print --in --fork --as-is --switch --branch --filter-mode --inline-height --keymap-mode --shell-widget --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --in)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --branch)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --filter-mode)
      COMPREPLY=($(compgen -W "global host workspace directory branch" -- "${cur}"))
      return 0
      ;;
    --inline-height)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --keymap-mode)
      COMPREPLY=($(compgen -W "emacs vim-normal vim-insert auto" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session)
    opts="-h --help list show status search tail import push resume enable help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__enable)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help)
    opts="list show status search tail import push resume enable help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__import)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__help__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__import)
    opts="-h --harness --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --harness)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp amp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__list)
    opts="-h --workspace --since --limit --exclude-subagents --this-host --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --workspace)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --since)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__push)
    opts="-h --harness --session --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --harness)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp amp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --session)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__resume)
    opts="-h --print --in --fork --as-is --switch --branch --filter-mode --inline-height --keymap-mode --shell-widget --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --in)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --branch)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --filter-mode)
      COMPREPLY=($(compgen -W "global host workspace directory branch" -- "${cur}"))
      return 0
      ;;
    --inline-height)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --keymap-mode)
      COMPREPLY=($(compgen -W "emacs vim-normal vim-insert auto" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__search)
    opts="-h --harness --limit --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --harness)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp amp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__show)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__status)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__ai__subcmd__session__subcmd__tail)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config)
    opts="-h --help get set print check types enable disable help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__check)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__disable)
    opts="-h --help daemon output-capture threads"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__enable)
    opts="-h --help smolqlite daemon output-capture threads"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__get)
    opts="-r -v -h --resolved --verbose --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help)
    opts="get set print check types enable disable help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__check)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__disable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__get)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__print)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__set)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__help__subcmd__types)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__print)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__set)
    opts="-t -h --type --force --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --type)
      COMPREPLY=($(compgen -W "auto string boolean integer float" -- "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -W "auto string boolean integer float" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__config__subcmd__types)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__contributors)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon)
    opts="-h --daemonize --show-logs --help start status stop restart help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__help)
    opts="start status stop restart help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__help__subcmd__restart)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__help__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__help__subcmd__stop)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__restart)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__start)
    opts="-h --daemonize --show-logs --force --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__status)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__daemon__subcmd__stop)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__default__subcmd__config)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture)
    opts="-h --help status stop start log search delete show snapshots stats apps login doctor help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__apps)
    opts="-h --write --no-write --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__delete)
    opts="-h --app --after --before --all --id --yes --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --app)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --after)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --before)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --id)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__doctor)
    opts="-h --outline --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --outline)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help)
    opts="status stop start log search delete show snapshots stats apps login doctor help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__apps)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__doctor)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__log)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__login)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__snapshots)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__stats)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__help__subcmd__stop)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__log)
    opts="-h --limit --kind --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --kind)
      COMPREPLY=($(compgen -W "active dialog background notification" -- "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "table json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__login)
    opts="-h --shell --in-desktop-session --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --shell)
      COMPREPLY=($(compgen -W "sh fish nu" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__search)
    opts="-h --app --kind --after --before --limit --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --app)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --kind)
      COMPREPLY=($(compgen -W "active dialog background notification" -- "${cur}"))
      return 0
      ;;
    --after)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --before)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__show)
    opts="-h --first --snapshot --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --snapshot)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__snapshots)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "table json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__start)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__stats)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__status)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__desktop__subcmd__capture__subcmd__stop)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__doctor)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles)
    opts="-h --help alias var help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__alias)
    opts="-h --help list help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__alias__subcmd__help)
    opts="list help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__alias__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__alias__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__alias__subcmd__list)
    opts="-r -n -v -h --sort-by --reverse --name --value --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --sort-by)
      COMPREPLY=($(compgen -W "name value" -- "${cur}"))
      return 0
      ;;
    --name)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --value)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -v)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__help)
    opts="alias var help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__help__subcmd__alias)
    opts="list"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__help__subcmd__alias__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__help__subcmd__var)
    opts="list"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__help__subcmd__var__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__var)
    opts="-h --help list help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__var__subcmd__help)
    opts="list help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__var__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__var__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__dotfiles__subcmd__var__subcmd__list)
    opts="-r -n -v -h --sort-by --reverse --name --value --exports-only --shell-only --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --sort-by)
      COMPREPLY=($(compgen -W "name value" -- "${cur}"))
      return 0
      ;;
    --name)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --value)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -v)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__gen__subcmd__completions)
    opts="-s -o -h --shell --out-dir --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --shell)
      COMPREPLY=($(compgen -W "bash elvish fish nushell powershell zsh" -- "${cur}"))
      return 0
      ;;
    -s)
      COMPREPLY=($(compgen -W "bash elvish fish nushell powershell zsh" -- "${cur}"))
      return 0
      ;;
    --out-dir)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -o)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__gen__subcmd__reference)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help)
    opts="search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd____internal)
    opts="prepare-search-index pty-proxy-active print-exe persist-clipboard"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd____internal_)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd____internal__subcmd__persist__subcmd__clipboard)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd____internal__subcmd__prepare__subcmd__search__subcmd__index)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd____internal__subcmd__print__subcmd__exe)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd____internal__subcmd__pty__subcmd__proxy__subcmd__active)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account)
    opts="login register logout delete change-password link"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account__subcmd__change__subcmd__password)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account__subcmd__link)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account__subcmd__login)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account__subcmd__logout)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__account__subcmd__register)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai)
    opts="init inline session resume"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__inline)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session)
    opts="list show status search tail import push resume enable"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__import)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__ai__subcmd__session__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config)
    opts="get set print check types enable disable"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__check)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__disable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__get)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__print)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__set)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__config__subcmd__types)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__contributors)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__daemon)
    opts="start status stop restart"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__daemon__subcmd__restart)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__daemon__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__daemon__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__daemon__subcmd__stop)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__default__subcmd__config)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture)
    opts="status stop start log search delete show snapshots stats apps login doctor"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__apps)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__doctor)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__log)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__login)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__snapshots)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__stats)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__desktop__subcmd__capture__subcmd__stop)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__doctor)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__dotfiles)
    opts="alias var"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__dotfiles__subcmd__alias)
    opts="list"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__dotfiles__subcmd__alias__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__dotfiles__subcmd__var)
    opts="list"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__dotfiles__subcmd__var__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 5 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__gen__subcmd__completions)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__gen__subcmd__reference)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history)
    opts="start end tail list last init-store prune dedup"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__dedup)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__end)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__init__subcmd__store)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__last)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__prune)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__history__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__hook)
    opts="install"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__hook__subcmd__install)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__hub)
    opts="unshare share label"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__hub__subcmd__label)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__hub__subcmd__share)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__hub__subcmd__unshare)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import)
    opts="auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__auto)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__bash)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__fish)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__mcfly)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__nu)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__nu__subcmd__hist__subcmd__db)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__powershell)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__replxx)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__resh)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__xonsh)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__xonsh__subcmd__sqlite)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__zsh)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__import__subcmd__zsh__subcmd__hist__subcmd__db)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__info)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__interrupt)
    opts="status on off"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__interrupt__subcmd__off)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__interrupt__subcmd__on)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__interrupt__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__key)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__kv)
    opts="set delete get list rebuild"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__kv__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__kv__subcmd__get)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__kv__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__kv__subcmd__rebuild)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__kv__subcmd__set)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__login)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__logout)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__mcp)
    opts="serve-local install"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__mcp__subcmd__install)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__mcp__subcmd__serve__subcmd__local)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__output)
    opts="search"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__output__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__pty__subcmd__proxy)
    opts="init rex-reader rex-start"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__pty__subcmd__proxy__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__reader)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__register)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts)
    opts="new run list get edit delete"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts__subcmd__edit)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts__subcmd__get)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts__subcmd__new)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__scripts__subcmd__run)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__setup)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__stats)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store)
    opts="status rebuild rekey compact purge verify push pull"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__compact)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__pull)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__purge)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__rebuild)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__rekey)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__store__subcmd__verify)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__sync)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads)
    opts="setup list show status search tail import push resume enable"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__import)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__setup)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__threads__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__trick__subcmd__or__subcmd__treat)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__update)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__uuid)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__workspace)
    opts="init org"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__workspace__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__workspace__subcmd__org)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__wrapped)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__wrapped__subcmd__gfx)
    opts="play probe"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__wrapped__subcmd__gfx__subcmd__play)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__help__subcmd__wrapped__subcmd__gfx__subcmd__probe)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history)
    opts="-h --help start end tail list last init-store prune dedup help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__dedup)
    opts="-n -b -h --dry-run --before --dupkeep --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --before)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -b)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --dupkeep)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__end)
    opts="-e -d -h --exit --duration --hook --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --exit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -e)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --duration)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -d)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help)
    opts="start end tail list last init-store prune dedup help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__dedup)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__end)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__init__subcmd__store)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__last)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__prune)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__help__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__init__subcmd__store)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__last)
    opts="-f -h --human --cmd-only --tz --timezone --format --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --timezone)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --tz)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --format)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -f)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__list)
    opts="-c -s -r -f -h --cwd --session --human --cmd-only --print0 --reverse --tz --timezone --format --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --reverse)
      COMPREPLY=($(compgen -W "true false" -- "${cur}"))
      return 0
      ;;
    -r)
      COMPREPLY=($(compgen -W "true false" -- "${cur}"))
      return 0
      ;;
    --timezone)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --tz)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --format)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -f)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__prune)
    opts="-n -h --dry-run --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__start)
    opts="-h --command-from-env --author --author-kind --intent --hook --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --author)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --author-kind)
      COMPREPLY=($(compgen -W "user agent" -- "${cur}"))
      return 0
      ;;
    --intent)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__history__subcmd__tail)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hook)
    opts="-h --help install help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hook__subcmd__help)
    opts="install help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hook__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hook__subcmd__help__subcmd__install)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hook__subcmd__install)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub)
    opts="-h --help unshare share label help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__help)
    opts="unshare share label help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__help__subcmd__label)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__help__subcmd__share)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__help__subcmd__unshare)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__label)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__share)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__hub__subcmd__unshare)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import)
    opts="-h --help auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__auto)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__bash)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__fish)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help)
    opts="auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__auto)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__bash)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__fish)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__mcfly)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__nu)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__nu__subcmd__hist__subcmd__db)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__powershell)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__replxx)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__resh)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__xonsh)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__xonsh__subcmd__sqlite)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__zsh)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__help__subcmd__zsh__subcmd__hist__subcmd__db)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__mcfly)
    opts="-f -h --file --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --file)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -f)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__nu)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__nu__subcmd__hist__subcmd__db)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__powershell)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__replxx)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__resh)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__xonsh)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__xonsh__subcmd__sqlite)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__zsh)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__import__subcmd__zsh__subcmd__hist__subcmd__db)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__info)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__init)
    opts="-h --disable-ctrl-r --disable-up-arrow --bind-ai-resume --disable-ai --help zsh bash fish nu xonsh powershell"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt)
    opts="-h --help status on off help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__help)
    opts="status on off help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__help__subcmd__off)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__help__subcmd__on)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__off)
    opts="-h --session --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --session)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__on)
    opts="-h --session --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --session)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__interrupt__subcmd__status)
    opts="-h --session --json --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --session)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__key)
    opts="-h --base64 --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv)
    opts="-h --help set delete get list rebuild help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__delete)
    opts="-n -h --namespace --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --namespace)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__get)
    opts="-n -h --namespace --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --namespace)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help)
    opts="set delete get list rebuild help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help__subcmd__get)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help__subcmd__rebuild)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__help__subcmd__set)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__list)
    opts="-n -a -h --namespace --all-namespaces --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --namespace)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__rebuild)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__kv__subcmd__set)
    opts="-k -n -h --key --namespace --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --key)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -k)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --namespace)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__login)
    opts="-u -p -k -t -h --username --password --key --totp-code --reset-store --from-registration --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --username)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -u)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -p)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --key)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -k)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --totp-code)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__logout)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp)
    opts="-h --help serve-local install help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp__subcmd__help)
    opts="serve-local install help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp__subcmd__help__subcmd__install)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp__subcmd__help__subcmd__serve__subcmd__local)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp__subcmd__install)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__mcp__subcmd__serve__subcmd__local)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__output)
    opts="-h --help search help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__output__subcmd__help)
    opts="search help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__output__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__output__subcmd__help__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__output__subcmd__search)
    opts="-C -h --limit --context --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --context)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -C)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy)
    opts="-h --debug-markers --shell --help init rex-reader rex-start help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --shell)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__help)
    opts="init rex-reader rex-start help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__rex__subcmd__reader)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__help__subcmd__rex__subcmd__start)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__init)
    opts="-h --help zsh bash fish nu"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__reader)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__pty__subcmd__proxy__subcmd__rex__subcmd__start)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__register)
    opts="-u -p -e -h --username --password --email --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --username)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -u)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --password)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -p)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --email)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -e)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__resume)
    opts="-h --print --in --fork --as-is --switch --branch --filter-mode --inline-height --keymap-mode --shell-widget --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --in)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --branch)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --filter-mode)
      COMPREPLY=($(compgen -W "global host workspace directory branch" -- "${cur}"))
      return 0
      ;;
    --inline-height)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --keymap-mode)
      COMPREPLY=($(compgen -W "emacs vim-normal vim-insert auto" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts)
    opts="-h --help new run list get edit delete help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__delete)
    opts="-f -h --force --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__edit)
    opts="-d -t -s -h --description --tags --no-tags --rename --shebang --script --no-edit --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --description)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -d)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --tags)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --rename)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --shebang)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -s)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --script)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__get)
    opts="-s -h --script --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help)
    opts="new run list get edit delete help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__delete)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__edit)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__get)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__new)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__help__subcmd__run)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__list)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__new)
    opts="-d -t -s -h --description --tags --shebang --script --last --no-edit --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --description)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -d)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --tags)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --shebang)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -s)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --script)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --last)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__scripts__subcmd__run)
    opts="-v -h --var --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --var)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -v)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__search)
    opts="-c -e -b -i -r -f -h --cwd --exclude-cwd --exit --exclude-exit --before --after --limit --offset --interactive --filter-mode --search-mode --shell-up-key-binding --keymap-mode --human --cmd-only --print0 --delete --delete-it-all --reverse --tz --timezone --format --style --inline-height --author --include-duplicates --result-file --shell --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --cwd)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -c)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --exclude-cwd)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --exit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -e)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --exclude-exit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --before)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -b)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --after)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --offset)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --filter-mode)
      COMPREPLY=($(compgen -W "global host session directory workspace session-preload" -- "${cur}"))
      return 0
      ;;
    --search-mode)
      COMPREPLY=($(compgen -W "prefix fulltext fuzzy daemon-fuzzy" -- "${cur}"))
      return 0
      ;;
    --keymap-mode)
      COMPREPLY=($(compgen -W "emacs vim-normal vim-insert auto" -- "${cur}"))
      return 0
      ;;
    --timezone)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --tz)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --format)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -f)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "json ndjson" -- "${cur}"))
      return 0
      ;;
    --inline-height)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --author)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --result-file)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --shell)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__setup)
    opts="-h --yes --only --no-import --shell-history --no-shell-history --shells --output-capture --no-output-capture --desktop-capture --no-desktop-capture --desktop-apps --threads --no-threads --agent-history --no-agent-history --agents --ctrl-r --no-ctrl-r --up-arrow --no-up-arrow --ai-resume --no-ai-resume --mcp --no-mcp --mods --no-mods --daemon --no-daemon --sync --sync-mode --hub --no-hub --upload-threads --backfill --no-backfill --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --shells)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --desktop-apps)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --agents)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --sync)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --sync-mode)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --upload-threads)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__stats)
    opts="-c -n -h --count --ngram-size --filter-mode --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --count)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -c)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --ngram-size)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -n)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --filter-mode)
      COMPREPLY=($(compgen -W "global host session directory workspace session-preload" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__status)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store)
    opts="-h --help status rebuild rekey compact purge verify push pull help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__compact)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help)
    opts="status rebuild rekey compact purge verify push pull help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__compact)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__pull)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__purge)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__rebuild)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__rekey)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__help__subcmd__verify)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__pull)
    opts="-t -h --tag --force --page --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --tag)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --page)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__purge)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__push)
    opts="-t -h --tag --host --force --page --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --tag)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    -t)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --host)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --page)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__rebuild)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__rekey)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__status)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__store__subcmd__verify)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__sync)
    opts="-f -h --force --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads)
    opts="-h --help setup list show status search tail import push resume enable help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__enable)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help)
    opts="setup list show status search tail import push resume enable help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__enable)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__import)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__list)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__push)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__resume)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__search)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__setup)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__show)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__status)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__help__subcmd__tail)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__import)
    opts="-h --harness --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --harness)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp amp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__list)
    opts="-h --workspace --since --limit --exclude-subagents --this-host --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --workspace)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --since)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__push)
    opts="-h --harness --session --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --harness)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp amp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --session)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__resume)
    opts="-h --print --in --fork --as-is --switch --branch --filter-mode --inline-height --keymap-mode --shell-widget --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --in)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --branch)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --filter-mode)
      COMPREPLY=($(compgen -W "global host workspace directory branch" -- "${cur}"))
      return 0
      ;;
    --inline-height)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --keymap-mode)
      COMPREPLY=($(compgen -W "emacs vim-normal vim-insert auto" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__search)
    opts="-h --harness --limit --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --harness)
      COMPREPLY=($(compgen -W "claude-code codex copilot grok hermes kiro opencode pi omp amp vibe antigravity" -- "${cur}"))
      return 0
      ;;
    --limit)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__setup)
    opts="-h --yes --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__show)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__status)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__threads__subcmd__tail)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "auto plain pretty json ndjson" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__trick__subcmd__or__subcmd__treat)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__update)
    opts="-h --check --version --prerelease --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --version)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__uuid)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace)
    opts="-h --help init org help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace__subcmd__help)
    opts="init org help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace__subcmd__help__subcmd__init)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace__subcmd__help__subcmd__org)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace__subcmd__init)
    opts="-h --org --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --org)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__workspace__subcmd__org)
    opts="-h --style --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --style)
      COMPREPLY=($(compgen -W "plain json" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped)
    opts="-h --mode --demo --explain-age --explain-quotes --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --mode)
      COMPREPLY=($(compgen -W "auto gfx tui" -- "${cur}"))
      return 0
      ;;
    --demo)
      COMPREPLY=($(compgen -W "typical agent-heavy artisan ancient toddler insomniac tie solo" -- "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx)
    opts="-h --help play probe help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 2 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx__subcmd__help)
    opts="play probe help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx__subcmd__help__subcmd__help)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx__subcmd__help__subcmd__play)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx__subcmd__help__subcmd__probe)
    opts=""
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 4 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx__subcmd__play)
    opts="-h --protocol --any-terminal --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    --protocol)
      COMPREPLY=($(compgen -f "${cur}"))
      return 0
      ;;
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  atuin__subcmd__wrapped__subcmd__gfx__subcmd__probe)
    opts="-h --help"
    if [[ ${cur} == -* || ${COMP_CWORD} -eq 3 ]]; then
      COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
      return 0
    fi
    case "${prev}" in
    *)
      COMPREPLY=()
      ;;
    esac
    COMPREPLY=($(compgen -W "${opts}" -- "${cur}"))
    return 0
    ;;
  esac
}

if [[ "${BASH_VERSINFO[0]}" -eq 4 && "${BASH_VERSINFO[1]}" -ge 4 || "${BASH_VERSINFO[0]}" -gt 4 ]]; then
  complete -F _atuin -o nosort -o bashdefault -o default atuin
else
  complete -F _atuin -o bashdefault -o default atuin
fi
