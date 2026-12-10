-module(pm_ruleset).

-include_lib("damsel/include/dmsl_domain_thrift.hrl").
-include_lib("damsel/include/dmsl_payproc_thrift.hrl").

%% API
-export([reduce_payment_routing_ruleset/3]).
-export([compute_routing/3]).

-define(const(Bool), {constant, Bool}).

-type payment_routing_ruleset() :: dmsl_domain_thrift:'RoutingRuleset'().
-type computed_routing_ruleset() :: dmsl_payproc_thrift:'ComputedRoutingRuleset'().
-type varset() :: pm_selector:varset().
-type domain_revision() :: pm_domain:revision().

%% Deprecated: ComputeRoutingRuleset

-spec reduce_payment_routing_ruleset(payment_routing_ruleset(), varset(), domain_revision()) ->
    payment_routing_ruleset() | no_return().
reduce_payment_routing_ruleset(#domain_RoutingRuleset{entries = Entries} = RuleSet, VS, DomainRevision) when
    Entries =/= undefined
->
    log_reduce_start(VS),
    RuleSet#domain_RoutingRuleset{
        entries = reduce_payment_routing_entries(Entries, VS, DomainRevision)
    };
reduce_payment_routing_ruleset(RuleSet, VS, DomainRevision) ->
    log_reduce_start(VS),
    RuleSet#domain_RoutingRuleset{
        decisions = reduce_payment_routing_decisions(RuleSet#domain_RoutingRuleset.decisions, VS, DomainRevision)
    }.

reduce_payment_routing_entries(Entries, VS, Rev) ->
    lists:foldr(
        fun(E, AccIn) ->
            Predicate = E#domain_RoutingEntry.allowed,
            case pm_selector:reduce_predicate(Predicate, VS, Rev) of
                ?const(false) ->
                    log_entry_rejected(E),
                    AccIn;
                ?const(true) = ReducedPredicate ->
                    [E#domain_RoutingEntry{allowed = ReducedPredicate} | AccIn];
                _ ->
                    logger:warning(
                        "Routing rule misconfiguration, can't reduce entry. Predicate: ~p~nVarset:~n~p",
                        [Predicate, VS]
                    ),
                    [E | AccIn]
            end
        end,
        [],
        Entries
    ).

reduce_payment_routing_decisions({delegates, Delegates}, VS, Rev) ->
    reduce_payment_routing_delegates(Delegates, VS, Rev);
reduce_payment_routing_decisions({candidates, Candidates}, VS, Rev) ->
    reduce_payment_routing_candidates(Candidates, VS, Rev).

reduce_payment_routing_delegates([], _VS, _Rev) ->
    {delegates, []};
reduce_payment_routing_delegates([D | Delegates], VS, Rev) ->
    Predicate = D#domain_RoutingDelegate.allowed,
    RuleSetRef = D#domain_RoutingDelegate.ruleset,
    case pm_selector:reduce_predicate(Predicate, VS, Rev) of
        ?const(false) ->
            logger:log(
                info,
                "Routing delegate rejected. Delegate: ~p~nPredicate: ~p",
                [D, Predicate],
                logger:get_process_metadata()
            ),
            reduce_payment_routing_delegates(Delegates, VS, Rev);
        ?const(true) ->
            case get_payment_routing_ruleset(RuleSetRef, Rev) of
                #domain_RoutingRuleset{entries = undefined, decisions = Decisions} ->
                    reduce_payment_routing_decisions(Decisions, VS, Rev);
                #domain_RoutingRuleset{} ->
                    %% Decisions can't hold entries, ComputeRouting should be used instead
                    error({misconfiguration, {'Delegate refers to a ruleset with entries', RuleSetRef}})
            end;
        _ ->
            logger:warning(
                "Routing rule misconfiguration, can't reduce decision. Predicate: ~p~n Varset:~n~p",
                [Predicate, VS]
            ),
            {delegates, [D | Delegates]}
    end.

reduce_payment_routing_candidates(Candidates, VS, Rev) ->
    {candidates,
        lists:foldr(
            fun(C, AccIn) ->
                Predicate = C#domain_RoutingCandidate.allowed,
                case pm_selector:reduce_predicate(Predicate, VS, Rev) of
                    ?const(false) ->
                        logger:log(
                            info,
                            "Routing candidate rejected. Candidate: ~p~nPredicate: ~p",
                            [C, Predicate],
                            logger:get_process_metadata()
                        ),
                        AccIn;
                    ?const(true) = ReducedPredicate ->
                        ReducedCandidate = C#domain_RoutingCandidate{
                            allowed = ReducedPredicate
                        },
                        [ReducedCandidate | AccIn];
                    _ ->
                        logger:warning(
                            "Routing rule misconfiguration, can't reduce decision. Predicate: ~p~nVarset:~n~p",
                            [Predicate, VS]
                        ),
                        [C | AccIn]
                end
            end,
            [],
            Candidates
        )}.

%% ComputeRouting

-spec compute_routing(payment_routing_ruleset(), varset(), domain_revision()) ->
    computed_routing_ruleset() | no_return().
compute_routing(RuleSet, VS, DomainRevision) ->
    log_reduce_start(VS),
    compute_ruleset(RuleSet, VS, DomainRevision).

compute_ruleset(#domain_RoutingRuleset{name = Name, description = Description} = RuleSet, VS, Rev) ->
    #payproc_ComputedRoutingRuleset{
        name = Name,
        description = Description,
        entries = compute_entries(get_routing_entries(RuleSet, VS, Rev), VS, Rev)
    }.

%% A ruleset defined with decisions is read as entries. Candidates keep their settings.
%% Delegates stay a switch: only the first delegate with a true condition is kept.
get_routing_entries(#domain_RoutingRuleset{entries = Entries}, _VS, _Rev) when Entries =/= undefined ->
    Entries;
get_routing_entries(#domain_RoutingRuleset{decisions = {candidates, Candidates}}, _VS, _Rev) ->
    [candidate_to_entry(C) || C <- Candidates];
get_routing_entries(#domain_RoutingRuleset{decisions = {delegates, Delegates}} = RuleSet, VS, Rev) ->
    case select_delegate(Delegates, VS, Rev) of
        {ok, Entry} ->
            [Entry];
        {error, not_found} ->
            misconfigured({'No routing delegate matches', RuleSet#domain_RoutingRuleset.name}, VS)
    end;
get_routing_entries(#domain_RoutingRuleset{decisions = undefined}, _VS, _Rev) ->
    [].

candidate_to_entry(#domain_RoutingCandidate{
    description = Description,
    allowed = Allowed,
    terminal = TerminalRef,
    priority = Priority,
    weight = Weight,
    pin = Pin,
    affinity = Affinity
}) ->
    #domain_RoutingEntry{
        description = Description,
        allowed = Allowed,
        priority = Priority,
        weight = Weight,
        pin = Pin,
        target = {terminal, TerminalRef},
        affinity = Affinity
    }.

select_delegate([], _VS, _Rev) ->
    {error, not_found};
select_delegate([D | Delegates], VS, Rev) ->
    #domain_RoutingDelegate{description = Description, allowed = Predicate, ruleset = RuleSetRef} = D,
    case pm_selector:reduce_predicate(Predicate, VS, Rev) of
        ?const(false) ->
            logger:log(
                info,
                "Routing delegate rejected. Delegate: ~p~nPredicate: ~p",
                [D, Predicate],
                logger:get_process_metadata()
            ),
            select_delegate(Delegates, VS, Rev);
        ?const(true) = ReducedPredicate ->
            {ok, #domain_RoutingEntry{
                description = Description,
                allowed = ReducedPredicate,
                target = {ruleset, RuleSetRef}
            }};
        _ ->
            misconfigured({'Could not reduce routing delegate predicate', D}, VS)
    end.

compute_entries(Entries, VS, Rev) ->
    lists:foldr(
        fun(E, AccIn) ->
            Predicate = E#domain_RoutingEntry.allowed,
            case pm_selector:reduce_predicate(Predicate, VS, Rev) of
                ?const(false) ->
                    log_entry_rejected(E),
                    AccIn;
                ?const(true) ->
                    [compute_entry(E, VS, Rev) | AccIn];
                _ ->
                    misconfigured({'Could not reduce routing entry predicate', E}, VS)
            end
        end,
        [],
        Entries
    ).

compute_entry(Entry, VS, Rev) ->
    #domain_RoutingEntry{
        description = Description,
        priority = Priority,
        weight = Weight,
        pin = Pin,
        target = Target,
        affinity = Affinity
    } = Entry,
    #payproc_ComputedRoutingEntry{
        description = Description,
        priority = Priority,
        weight = Weight,
        pin = Pin,
        target = compute_target(Target, VS, Rev),
        affinity = Affinity
    }.

compute_target({terminal, TerminalRef}, _VS, _Rev) ->
    {terminal, TerminalRef};
compute_target({ruleset, RuleSetRef}, VS, Rev) ->
    RuleSet = get_payment_routing_ruleset(RuleSetRef, Rev),
    {ruleset, #payproc_ComputedRoutingTargetRuleset{
        ref = RuleSetRef,
        ruleset = compute_ruleset(RuleSet, VS, Rev)
    }}.

-spec misconfigured(term(), varset()) -> no_return().
misconfigured(Reason, VS) ->
    logger:warning("Routing rule misconfiguration. Reason: ~p~nVarset:~n~p", [Reason, VS]),
    throw(#payproc_RuleSetMisconfigured{
        reason = unicode:characters_to_binary(io_lib:format("~0tp", [Reason]))
    }).

%%

log_reduce_start(VS) ->
    logger:log(
        info,
        "Routing start reduce ruleset with varset: ~p",
        [VS],
        logger:get_process_metadata()
    ).

log_entry_rejected(#domain_RoutingEntry{allowed = Predicate} = E) ->
    logger:log(
        info,
        "Routing entry rejected. Entry: ~p~nPredicate: ~p",
        [E, Predicate],
        logger:get_process_metadata()
    ).

get_payment_routing_ruleset(RuleSetRef, DomainRevision) ->
    pm_domain:get(DomainRevision, {routing_rules, RuleSetRef}).
