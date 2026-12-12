" Vim syntax file
" Language:     NGS
" Maintainer:   Ilya Sher
" URL:			
" Release Coordinator:	
" ----------------------------------------------------------------------------
"
" if exists("b:current_syntax")
"   finish
" endif

setf ngs
syn match   ngsOperator "[-~!^&|*/%+=<>`]\+"
syn match   ngsComment " #.*" contains=ngsTodo
syn match   ngsComment "^\s*#.*" contains=ngsTodo
syn match   ngsComment "^[ \t]*doc .*" contains=ngsTodo
"syn match   ngsTest "^TEST .*"
syn keyword ngsKeyword A B C and block break breaks catch collector collect cond continue continues econd ematch eswitch do F global guard local match ns or return returns section switch TEST throw throws tor try type upvar while with X Y Z .. ...
syn keyword ngsConditional if then else
syn keyword ngsRepeat for

" Generated types - start (helper-scripts/update-syntax.ngs)
syn keyword ngsType Absent AllOf AnsiTerminal Any AnyOf ArgsMismatch Arr ArrDiff ArrIter ArrLike ArrSplatMethodParam AssertFail AtPath AwsElb AwsElbRes AwsImage AwsImageRes AwsInstance AwsInstanceRes AwsRecordSet AwsRecordSetRes AwsRes AwsResDef AwsSecGroup AwsSecGroupRes AwsSubnet AwsSubnetRes AwsVpc AwsVpcRes
syn keyword ngsType Backtrace BasenameArgumentFail BasicType BasicTypeInstance Block BlockDevice BlockingList Bool Box BoxFail Branch
syn keyword ngsType CError CLib CSym C_DIR C_FTS C_FTSENT CallFail Capture CdFail CharDevice CleanupPolicy CollectingPipeFromChildToParentProcess Command CommandLineHelp CommandLineUsage CommandRedir CommandsPipe CommandsPipeline CompileFail Cond ConstIter
syn keyword ngsType DecodeFail DecodeHints Deep DeepCopyable DelimStr DeprecatedTopLevelHashlike Diff Dir DirEntry DirFail DivisionByZero DlopenFail DontKnowHowToCall Duration DynVar
syn keyword ngsType Each Eachable Eachable1 Eachable2 ElementNotFound EmptyArrayFail EmptyBox EmptyEachableFail EmptyListFail Enum Error ExactPresence Exception Executor Exit ExitCodeFail ExitException ExpBackIter
syn keyword ngsType FFI Failure FailuresException FatalError FieldNotFound FifoFile File FileIOFail FilterIter FnmatchFail FullBox Fun FunIter
syn keyword ngsType Glob GlobalNotFound
syn keyword ngsType Hash HashDiff HashIter HashLike HashSplatMethodParam Holder Hook
syn keyword ngsType IP IPAddr IPNet IfExists Ifx IndexNotFound InstantiatingAbstractType Int InternalError InvalidArgument InvalidCommandLineArguments Iter ItermTerminal
syn keyword ngsType JWT JsonDataViaGet JsonDataViaHash JsonDecodeFail
syn keyword ngsType KV KeepCleanupPolicy KeepOnErrorCleanupPolicy KeyNotFound KillFail
syn keyword ngsType LLHashEntry Lines List Lit Lock LockFail LookupFail
syn keyword ngsType MainFail MapIter MatchContext MatchFailure MatchResult MatchSuccess MaybeFile MaybeIfx MaybePfx MaybeSfx MethodNotFound MethodParam MethodParams MultiHash MultiMethod MustIfx MustPfx MustSfx
syn keyword ngsType NamedInstances Namespace NamespaceUsage NativeMethod NgsStrComp NgsStrCompExp NgsStrCompImm NgsStrCompSplatExp NoData NoEmptyInit NoNext NoTerminal NormalExit NormalType NormalTypeConstructor NormalTypeInstance Not NotImplemented Null Num NumRange
syn keyword ngsType OptionalMethodParam
syn keyword ngsType ParamsMatchN ParamsMatchY PartialPresence Path PatternAction Pfx Pipe PipeCreateFail PipeFromChildProcess PipeFromChildToParentProcess PipeFromParentToChildProcess PipeToChildProcess PredRange Presence Present Process ProcessFail ProcessRedir ProcessesPipeline Program ProgramNotFound
syn keyword ngsType QueryParams
syn keyword ngsType Range RangeIter ReadFail ReadingPipeBetweenChildren Real RecIter ReentrantLock RegExp RegExpCompileFail RemoveCleanupPolicy Repeat RequireFail RequiredMethodParam Res ResDef ResetPath Result ResultFail Results ResultsException RetryAssertFail RetryBodyMissing RetryFail ReturnFromBlock
syn keyword ngsType SemanticOutput Seq Set Sfx SkipError SleepFail SocketFile SplatMethodParam StackDepthFail StackOverflow Stat StatFail Stats Str SubSeq Success SwitchFail SwitchParseFail Symlink
syn keyword ngsType Table Terminal Test TestFail TestLoadFail TestMessage TestRun TestsResults Thread ThreadFail ThreadedExecutor Threads Time TimeFail TmpDir TmpFile TmpFsObj TmuxTerminal TrContext TrFail TrTopLevelSkipFail Transformed TtyCheckFail Type
syn keyword ngsType URI URL URLPath URN UndefinedLocalVar UndefinedUpVar UserDefinedMethod
syn keyword ngsType WriteFail WritingPipeBetweenChildren
syn keyword ngsType c_ffi_cif c_ffi_type c_pthread_attr_t c_pthread_cond_t c_pthread_mutex_t c_pthread_mutexattr_t c_pthread_t c_sockaddr c_sockaddr_in c_sockaddr_un c_tm
" Generated types - end (helper-scripts/update-syntax.ngs)

" Generated methods - start (helper-scripts/update-syntax.ngs)
syn keyword ngsFunction Arg Argv ArgvMatcher
syn keyword ngsFunction C_WEXITSTATUS C_WTERMSIG
syn keyword ngsFunction ExitCode
syn keyword ngsFunction JsonData
syn keyword ngsFunction SafeStr SeqId StrForTable Strs
syn keyword ngsFunction TODO
syn keyword ngsFunction Value
syn keyword ngsFunction _inspect_path_to_str
syn keyword ngsFunction abs accept access acquire after_first after_last all any apply args arr_splat arrange_scroll_area assert assert_array assert_base assert_bool assert_eq assert_exit_code assert_has assert_hash assert_hash_keys assert_hash_keys_values assert_in assert_match assert_min_len assert_output_has assert_path_exists assert_resolvable assert_string attrs avg
syn keyword ngsFunction band basename before_first before_last bind bootstrap bootstrap_exception_catch_wrapper bootstrap_invoke bootstrap_invoke_or_help bootstrap_print_compilation_warnings bootstrap_try_method bor bxor
syn keyword ngsFunction c_accept c_access c_bind c_chdir c_close c_closedir c_connect c_dlopen c_dup2 c_errno c_execve c_exit c_fcntl c_ffi_call c_ffi_prep_cif c_fnmatch c_fork c_fstat c_fts_close c_fts_open c_fts_read c_fts_set c_getpid c_getppid c_getsockname c_getsockopt c_gettimeofday c_gmtime c_isatty c_kill c_listen c_localtime c_lseek c_lstat c_mktime c_nanosleep c_open c_opendir c_pcre2_compile c_pcre2_match c_pipe c_poll c_pow c_pthread_attr_init c_pthread_cond_broadcast c_pthread_cond_destroy c_pthread_cond_init c_pthread_cond_signal c_pthread_cond_wait c_pthread_create c_pthread_join c_pthread_mutex_init c_pthread_mutex_lock c_pthread_mutex_unlock c_pthread_mutexattr_init c_pthread_mutexattr_settype c_pthread_self c_read c_readdir c_realpath c_recvfrom c_send c_socket c_stat c_strcasecmp c_strcmp c_strerror c_strftime c_strptime c_sysconf c_time c_waitid c_waitpid c_write cached calculate_num_cols_to_show call can ceil cell_display_width chdir child_fd chr close close_reading_end close_writing_end code column columns compile compute_status config connect converge copy count create created
syn keyword ngsFunction debug debug_enabled decode decode_base64 decode_hex decode_json decode_uri_component deep_copy deeper del delete descend dflt die digest dir drop dump dup2 dup2_reading_end dup2_writing_end duplicates
syn keyword ngsFunction each each_chunk each_group_test each_idx_key_val each_idx_val each_ik_val eachk eachv echo echo_cli echo_to encode encode_base64 encode_hex encode_html encode_html_attr encode_json encode_uri_component ends_with ensure ensure_array erase_in_line error escape_bash exception_specific_message exec exit expect
syn keyword ngsFunction fetch fields filter filterk filtero filterv finally find find_if_needed find_in_path finished finished_ok fire first flat_map flatten floor fnmatch fork framed
syn keyword ngsFunction get get_and_update getsockname getsockopt global_not_found_handler globals gmtime group
syn keyword ngsFunction handle has has_index has_no has_session_status hash hash_splat human_type_name hydrate
syn keyword ngsFunction id identity ids in index indexes inherit init inspect instantiate_param_dflt intersect intersperse ip is is_blocked_group is_private is_subtype isatty
syn keyword ngsFunction join
syn keyword ngsFunction keys kill
syn keyword ngsFunction last latest len limit lines listen ll_hash_entry_key ll_hash_entry_next ll_hash_entry_val ll_hash_head ll_hash_tail ll_is_global_variable_defined ll_maybe_wrap ll_resolve_global_variable ll_set_global_variable ll_thread_local load localtime log lower lstat lte
syn keyword ngsFunction main map map_base_idx map_idx_key_val map_idx_val mapk mapkv mapo mapv max maybe_print_stacktrace merge_sorted meta method_not_found_handler min move_cursor_up myip
syn keyword ngsFunction next nextv none nop normalize_presence_list not notify notify_all
syn keyword ngsFunction on_connect on_data on_end on_listen on_read on_read_end on_remote_close on_start only open opt_prop ord
syn keyword ngsFunction paginate parallel params parent_fd partial partial_tail partition partitionk partitionv peach peek pfilter pid pmap pop pop_title pos pow ppid print_exception print_exception_skip_fields progress ptimes push push_all push_title
syn keyword ngsFunction rand rand_uniq read realpath recvfrom reduce register_column reject rejectk rejectv release replace report req_prop require resolve_instruction_pointer restore_cursor retry retry_assert reverse round run
syn keyword ngsFunction save_cursor send set set_badge_format set_last_path_element set_scroll_area set_session_status set_title set_user_var shift skip sleep socket sort sortk sortv specific split srand starts_with stat status stdlib_aws_straighten_tags stdlib_split_on_delim store store_to strftime stty subset sum sysconf
syn keyword ngsFunction take tap test the_one throw_if_no_next time times tr trim trunc typeof
syn keyword ngsFunction uniq unshift update upper users_ids
syn keyword ngsFunction validate values
syn keyword ngsFunction wait warn when width without words write write_csi write_iterm_cmd write_iterm_csi write_osc write_st write_to
syn keyword ngsFunction zip
" Generated methods - end (helper-scripts/update-syntax.ngs)


" Special methods
syn keyword ngsPredefinedVariable init call args true false null
syn keyword ngsKeyword super
" Namespaces
syn keyword ngsNamespace AWS CHARS Doc OS

" strings
syn match   ngsSpecial contained #\$#
syn region  ngsString start=+'+ end=+'+ skip=+\\\\\|\\'+ contains=ngsSpecial
syn region  ngsString start=+"+ end=+"+ skip=+\\\\\|\\"+ contains=ngsSpecial
"syn region  ngsString start=+/+ end=+/+ skip=+\\\\\|\\"+ contains=ngsSpecial

syn match   ngsNumber "\<\d\+\>"

hi def link ngsComment Comment
hi def link ngsConditional Conditional
hi def link ngsConstant Constant
hi def link ngsFunction Function
hi def link ngsKeyword Keyword
hi def link ngsNumber Number
hi def link ngsOperator Operator
hi def link ngsPredefinedVariable Identifier
hi def link ngsRepeat Repeat
hi def link ngsSpecial Special
hi def link ngsString String
hi def link ngsTest PreProc
hi def link ngsTodo Todo
hi def link ngsType Type
hi def link ngsNamespace Keyword

let b:current_syntax = "ngs"

" vim: nowrap sw=4 sts=4 ts=4 et:
