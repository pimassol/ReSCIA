#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <functional>
#include <limits>
#include <map>
#include <numeric>
#include <string>
#include <unordered_map>
#include <vector>
#include "fh_cover.h"

namespace {
using Clock = std::chrono::steady_clock;
struct Bits {
  int n=0; std::vector<uint64_t> w;
  Bits() = default;
  explicit Bits(int size, bool all=false): n(size),w((size+63)/64,all?~uint64_t(0):0) {
    if(all && n%64) w.back()&=(uint64_t(1)<<(n%64))-1;
  }
  void set(int i){w[i/64]|=uint64_t(1)<<(i%64);}
  void reset(int i){w[i/64]&=~(uint64_t(1)<<(i%64));}
  bool has(int i)const{return i>=0&&i<n&&(w[i/64]&(uint64_t(1)<<(i%64)));}
  bool empty()const{for(auto a:w)if(a)return false;return true;}
  int count()const{int s=0;for(auto a:w){while(a){a&=a-1;++s;}}return s;}
  bool subset(const Bits& b)const{for(size_t i=0;i<w.size();++i)if(w[i]&~b.w[i])return false;return true;}
  bool intersects(const Bits& b)const{for(size_t i=0;i<w.size();++i)if(w[i]&b.w[i])return true;return false;}
  bool operator==(const Bits& b)const{return n==b.n&&w==b.w;}
  void unite(const Bits& b){for(size_t i=0;i<w.size();++i)w[i]|=b.w[i];}
  void intersect(const Bits& b){for(size_t i=0;i<w.size();++i)w[i]&=b.w[i];}
  bool subtract(const Bits& b){bool changed=false;for(size_t i=0;i<w.size();++i){auto z=w[i]&~b.w[i];changed|=z!=w[i];w[i]=z;}return changed;}
  std::string key()const{return std::string(reinterpret_cast<const char*>(w.data()),w.size()*sizeof(uint64_t));}
};
struct Term {int v;Bits b;};
using Rule=std::vector<Term>;
std::vector<int> ints(SEXP x){std::vector<int> a(XLENGTH(x));for(R_xlen_t i=0;i<XLENGTH(x);++i)a[i]=INTEGER(x)[i];return a;}
std::vector<Rule> readRules(SEXP x,const std::vector<int>& size){
  std::vector<Rule> out;out.reserve(XLENGTH(x));
  for(R_xlen_t i=0;i<XLENGTH(x);++i){SEXP q=VECTOR_ELT(x,i),vs=VECTOR_ELT(q,0),sets=VECTOR_ELT(q,1);Rule r;
    for(R_xlen_t j=0;j<XLENGTH(vs);++j){int v=INTEGER(vs)[j]-1;if(v<0||v>=int(size.size()))Rf_error("Invalid compiled variable index");Bits b(size[v]);SEXP a=VECTOR_ELT(sets,j);
      for(R_xlen_t k=0;k<XLENGTH(a);++k){int z=INTEGER(a)[k]-1;if(z<0||z>=size[v])Rf_error("Invalid compiled category index");b.set(z);}r.push_back({v,b});}
    std::sort(r.begin(),r.end(),[](const Term&a,const Term&b){return a.v<b.v;});out.push_back(std::move(r));}
  return out;
}
SEXP listNamed(const std::vector<std::string>& names){SEXP x=PROTECT(Rf_allocVector(VECSXP,names.size()));SEXP n=PROTECT(Rf_allocVector(STRSXP,names.size()));for(size_t i=0;i<names.size();++i)SET_STRING_ELT(n,i,Rf_mkChar(names[i].c_str()));Rf_setAttrib(x,R_NamesSymbol,n);UNPROTECT(2);return x;}
SEXP writeRule(const Rule&r){SEXP out=PROTECT(listNamed({"vars","values"})),vs=PROTECT(Rf_allocVector(INTSXP,r.size())),ss=PROTECT(Rf_allocVector(VECSXP,r.size()));
  for(size_t j=0;j<r.size();++j){INTEGER(vs)[j]=r[j].v+1;SEXP a=PROTECT(Rf_allocVector(INTSXP,r[j].b.count()));int k=0;for(int z=0;z<r[j].b.n;++z)if(r[j].b.has(z))INTEGER(a)[k++]=z+1;SET_VECTOR_ELT(ss,j,a);UNPROTECT(1);}SET_VECTOR_ELT(out,0,vs);SET_VECTOR_ELT(out,1,ss);UNPROTECT(3);return out;}
double elapsed(Clock::time_point t){return std::chrono::duration<double>(Clock::now()-t).count();}

// Every rule is a forbidden Cartesian product. Propagation only removes values
// when all other terms of that rule are necessarily true; it is therefore sound.
struct Solver {
  const std::vector<Rule>& rules;std::vector<int> sizes,obs;std::vector<double> cost;
  std::vector<std::vector<int>> incident;std::vector<int> best;
  double bestCost=std::numeric_limits<double>::infinity(),rootBound=0,limit,maxNodes;
  uint64_t nodes=0;bool halted=false,feasibility=false;Clock::time_point start=Clock::now();
  Solver(const std::vector<Rule>&r,std::vector<int>s,std::vector<int>o,std::vector<double>c,double t,double mn,bool f):rules(r),sizes(s),obs(o),cost(c),incident(s.size()),limit(t),maxNodes(mn),feasibility(f){for(size_t i=0;i<r.size();++i)for(auto&q:r[i])incident[q.v].push_back(i);}
  bool budget(){if(nodes>=maxNodes||elapsed(start)>=limit){halted=true;return false;}if((nodes&1023)==0)R_CheckUserInterrupt();return true;}
  bool propagate(std::vector<Bits>& d){
    for(auto&b:d)if(b.empty())return false;
    std::vector<int> queue(rules.size());std::iota(queue.begin(),queue.end(),0);std::vector<char> in(rules.size(),1);
    for(size_t at=0;at<queue.size();++at){int i=queue[at];in[i]=0;int flex=-1;bool satisfied=false,multiple=false;
      for(size_t j=0;j<rules[i].size();++j){auto&t=rules[i][j];if(!d[t.v].intersects(t.b)){satisfied=true;break;}if(!d[t.v].subset(t.b)){if(flex>=0)multiple=true;flex=j;}}
      if(satisfied||multiple)continue;
      if(flex<0)return false;
      auto&t=rules[i][flex];
      if(d[t.v].subtract(t.b)){if(d[t.v].empty())return false;for(int k:incident[t.v])if(!in[k]){queue.push_back(k);in[k]=1;}}
      if((at&4095)==0&&elapsed(start)>=limit){halted=true;return false;}
    }return true;
  }
  double bound(const std::vector<Bits>& d){double ans=0;std::vector<char> used(sizes.size(),0);
    for(size_t j=0;j<sizes.size();++j)if(!d[j].has(obs[j]))ans+=cost[j];
    // Disjoint failed edits provide an additional valid packing lower bound.
    for(auto&r:rules){bool failed=true,disjoint=true,already=false;double m=std::numeric_limits<double>::infinity();std::vector<int> can;
      for(auto&t:r){if(!t.b.has(obs[t.v])){failed=false;break;}if(!d[t.v].has(obs[t.v])){already=true;break;}if(d[t.v].count()>1){can.push_back(t.v);disjoint&=!used[t.v];m=std::min(m,cost[t.v]);}}
      if(failed&&!already&&disjoint&&!can.empty()){ans+=m;for(int v:can)used[v]=1;}}
    return ans;
  }
  void search(std::vector<Bits> d,bool root=false){if(!budget())return;++nodes;if(!propagate(d))return;double lb=bound(d);if(root)rootBound=lb;if(lb>=bestCost-1e-10)return;
    int choose=-1;double score=-1;
    for(size_t j=0;j<d.size();++j)if(d[j].count()>1&&d[j].has(obs[j])){if(incident[j].empty()){d[j]=Bits(sizes[j]);d[j].set(obs[j]);continue;}double s=double(incident[j].size())/d[j].count();if(s>score){score=s;choose=j;}}
    if(choose>=0){auto keep=d;keep[choose]=Bits(sizes[choose]);keep[choose].set(obs[choose]);search(std::move(keep));if(halted||bestCost<=rootBound+1e-10)return;d[choose].reset(obs[choose]);search(std::move(d));return;}
    int smallest=std::numeric_limits<int>::max();for(size_t j=0;j<d.size();++j){int n=d[j].count();if(n>1&&n<smallest){smallest=n;choose=j;}}
    if(choose>=0){Bits candidates=d[choose];for(int c=0;c<sizes[choose];++c)if(candidates.has(c)){auto branch=d;branch[choose]=Bits(sizes[choose]);branch[choose].set(c);search(std::move(branch));if(halted||bestCost<=rootBound+1e-10)return;}return;}
    best.assign(sizes.size(),-1);bestCost=0;for(size_t j=0;j<d.size();++j){for(int c=0;c<sizes[j];++c)if(d[j].has(c)){best[j]=c;break;}if(best[j]!=obs[j])bestCost+=cost[j];}
  }
};

bool contained(const Rule&a,const Rule&b){ // forbidden set a is contained in b
  if(a.size()<b.size())return false;
  size_t i=0;
  for(auto&t:b){while(i<a.size()&&a[i].v<t.v)++i;if(i==a.size()||a[i].v!=t.v||!a[i].b.subset(t.b))return false;}return true;
}
std::string ruleKey(const Rule&r,int omit=-1){std::string k;for(auto&t:r)if(t.v!=omit){k.append(reinterpret_cast<const char*>(&t.v),sizeof(int));auto z=t.b.key();int n=z.size();k.append(reinterpret_cast<const char*>(&n),sizeof(int));k+=z;}return k;}
struct Deriver {
  bool reference=false,fastInputs=false,agendaUsed=false,agendaScoped=false;
  std::vector<char> dirty,generatorAllowed;
  struct ScopeGroup {Bits mask;std::vector<int> ids;};
  std::vector<ScopeGroup> scopeGroups;
  std::unordered_map<std::string,int> scopeLookup;
  std::vector<std::vector<int>> scopeByArity;
  std::vector<Bits> ruleScope;
  std::vector<std::vector<int>> variableRules;
  size_t activeCount=0;
  std::vector<int> size;std::vector<Rule> rules;std::vector<char> active;
  std::vector<std::vector<int>> parents;std::vector<int> generator,origin;std::vector<std::string> kind;
  std::unordered_map<std::string,int> seen;uint64_t nodes=0,insertions=0;double maxEdits,maxNodes,limit,maxCreated;bool halted=false;std::string reason="complete";Clock::time_point start=Clock::now();
  Deriver(std::vector<int>s,double e,double n,double t,double c=std::numeric_limits<double>::infinity()):dirty(s.size(),0),generatorAllowed(s.size(),1),scopeByArity(s.size()+1),variableRules(s.size()),size(s),maxEdits(e),maxNodes(n),limit(t),maxCreated(c){}
  bool budget(){if(elapsed(start)>=limit){halted=true;reason="time_limit";}if(nodes>=maxNodes){halted=true;reason="node_limit";}if((nodes&1023)==0)R_CheckUserInterrupt();return !halted;}
  bool subsumed(const Rule& r) const {
    Bits mask(size.size());
    for (const auto& t:r) mask.set(t.v);
    for (size_t arity=0;arity<=r.size();++arity)
      for (int group:scopeByArity[arity])
        if (scopeGroups[group].mask.subset(mask))
          for (int i:scopeGroups[group].ids)
            if (active[i]&&contained(r,rules[i])) return true;
    return false;
  }
  bool add(Rule r,std::vector<int> p,int g,const std::string& how,int input=0){
    if(how!="explicit"&&!budget())return false;
    for(auto&t:r)if(t.b.empty())return false;
    r.erase(std::remove_if(r.begin(),r.end(),[&](const Term&t){return t.b.count()==size[t.v];}),r.end());
    std::string key=ruleKey(r);if(seen.count(key))return false;
    Bits mask(size.size());for(auto&t:r)mask.set(t.v);
    // Index by variable scope before testing category rectangles. This is a
    // sound filter: a subsuming edit cannot mention a variable absent from r.
    bool trustedInput=fastInputs&&how=="explicit";
    if(!trustedInput)for(size_t arity=0;arity<=r.size();++arity)for(int group:scopeByArity[arity])
      if(scopeGroups[group].mask.subset(mask))for(int i:scopeGroups[group].ids)
        if(active[i]&&contained(r,rules[i]))return false;
    if(how!="explicit"&&activeCount>=maxEdits){halted=true;reason="edit_limit";return false;}
    if(how!="explicit"&&rules.size()>=maxCreated){halted=true;reason="created_limit";return false;}
    std::vector<int> possible;
    if(!trustedInput&&r.empty()){possible.resize(rules.size());std::iota(possible.begin(),possible.end(),0);}
    else if(!trustedInput) {
      int pivot=r[0].v;
      for(auto&t:r)if(variableRules[t.v].size()<variableRules[pivot].size())pivot=t.v;
      possible=variableRules[pivot];
    }
    for(int i:possible)if(active[i]&&mask.subset(ruleScope[i])&&contained(rules[i],r)){active[i]=0;--activeCount;}
    int id=rules.size();seen[key]=id;
    auto scopeKey=mask.key();int group;
    auto found=scopeLookup.find(scopeKey);
    if(found==scopeLookup.end()){group=scopeGroups.size();scopeLookup[scopeKey]=group;
      scopeGroups.push_back({mask,{}});scopeByArity[r.size()].push_back(group);
    }else group=found->second;
    scopeGroups[group].ids.push_back(id);ruleScope.push_back(mask);
    for(auto&t:r){variableRules[t.v].push_back(id);if(generatorAllowed[t.v])dirty[t.v]=1;}
    rules.push_back(std::move(r));active.push_back(1);++activeCount;
    parents.push_back(p);generator.push_back(g);origin.push_back(input);kind.push_back(how);++insertions;return true;
  }
  void reduce(){bool change=true;while(change&&!halted){change=false;
    struct Group{int v;Bits uni;std::vector<int> ids;};std::unordered_map<std::string,Group> groups;
    for(size_t i=0;i<rules.size();++i)if(active[i])for(auto&t:rules[i]){std::string key=std::to_string(t.v)+":"+ruleKey(rules[i],t.v);auto it=groups.find(key);if(it==groups.end())groups.emplace(key,Group{t.v,t.b,{int(i)}});else{it->second.uni.unite(t.b);it->second.ids.push_back(i);}}
    for(auto&kv:groups){if(!budget())return;auto&g=kv.second;if(g.ids.size()<2)continue;Rule r=rules[g.ids[0]];for(auto&t:r)if(t.v==g.v)t.b=g.uni;std::vector<int> p;for(int x:g.ids)p.push_back(x+1);change|=add(std::move(r),p,g.v,"merge");}
  }}
  void generate(int v,const std::vector<int>& ids){
    struct Group{Bits mask;std::vector<int> members;};std::vector<Group> groups;std::unordered_map<std::string,int> lookup;Bits all(size[v]);
    for(int id:ids)if(active[id])for(auto&t:rules[id])if(t.v==v){auto key=t.b.key();auto it=lookup.find(key);if(it==lookup.end()){lookup[key]=groups.size();groups.push_back({t.b,{id}});all.unite(t.b);}else groups[it->second].members.push_back(id);}
    if(all.count()!=size[v]||groups.size()<2)return;
    // Snapshot rules: new insertions may invalidate vector references, and may
    // subsume old rules. Old rules remain logically sound generators.
    std::map<int,Rule> snapshot;for(auto&g:groups)for(int id:g.members)snapshot[id]=rules[id];
    std::vector<std::vector<int>> byCode(size[v]);for(size_t i=0;i<groups.size();++i)for(int c=0;c<size[v];++c)if(groups[i].mask.has(c))byCode[c].push_back(i);
    std::vector<int> selected;
    auto expand=[&](){std::vector<int> chosen;
      auto combinationOrder=selected;
      std::stable_sort(combinationOrder.begin(),combinationOrder.end(),[&](int a,int b){
        return groups[a].members.size()<groups[b].members.size();
      });
      std::function<void(size_t,Rule)> combine=[&](size_t k,Rule result){if(!budget())return;++nodes;
        if(k==combinationOrder.size()){std::vector<int> pp;for(int id:chosen)pp.push_back(id+1);add(std::move(result),pp,v,"derive");return;}
        // Every descendant intersects this residual with further conditions.
        // If it is already inside an active forbidden rectangle, all of its
        // descendants are redundant. This is unconditional FH subsumption.
        if(k>0&&subsumed(result))return;
        for(int id:groups[combinationOrder[k]].members){Rule next=result;bool ok=true;for(auto&t:snapshot[id])if(t.v!=v){auto it=std::lower_bound(next.begin(),next.end(),t.v,[](const Term&a,int b){return a.v<b;});if(it==next.end()||it->v!=t.v)next.insert(it,t);else{it->b.intersect(t.b);if(it->b.empty()){ok=false;break;}}}if(ok){chosen.push_back(id);combine(k+1,std::move(next));chosen.pop_back();}if(halted)return;}
      };combine(0,{});
    };
    std::function<void(Bits,std::vector<char>)> cover=[&](Bits covered,std::vector<char> excluded){if(!budget())return;++nodes;
      if(covered.count()==size[v]){for(size_t k=0;k<selected.size();++k){Bits other(size[v]);for(size_t j=0;j<selected.size();++j)if(j!=k)other.unite(groups[selected[j]].mask);if(other.count()==size[v])return;}expand();return;}
      int code=-1,best=std::numeric_limits<int>::max();for(int c=0;c<size[v];++c)if(!covered.has(c)){int n=0;for(int g:byCode[c])n+=!excluded[g];if(n<best){best=n;code=c;}if(n==0)return;}
      auto blocked=excluded;for(int g:byCode[code])if(!blocked[g]){selected.push_back(g);Bits next=covered;next.unite(groups[g].mask);auto child=blocked;child[g]=1;cover(std::move(next),std::move(child));selected.pop_back();blocked[g]=1;if(halted)return;}
    };cover(Bits(size[v]),std::vector<char>(groups.size(),0));
  }
  // Deliberately simple reference enumerator for the same FH elimination.
  // It is not labelled a translation of the original SVILUPPA pruning code.
  void generateReference(int v,const std::vector<int>& ids){
    std::vector<std::pair<int,Rule>> input;
    for(int id:ids)if(active[id])input.push_back({id,rules[id]});
    std::vector<int> chosen;
    std::function<void(size_t,Bits,Rule)> visit=[&](size_t at,Bits coverage,Rule residual){
      if(!budget()) return;
      ++nodes;
      if(coverage.count()==size[v]){
        for(size_t omit=0;omit<chosen.size();++omit){Bits other(size[v]);
          for(size_t j=0;j<chosen.size();++j)if(j!=omit)for(auto&t:input[chosen[j]].second)if(t.v==v)other.unite(t.b);
          if(other.count()==size[v])return;
        }
        std::vector<int> parents;for(int j:chosen)parents.push_back(input[j].first+1);
        add(std::move(residual),parents,v,"derive_reference");return;
      }
      if(at==input.size())return;
      Bits possible=coverage;
      for(size_t j=at;j<input.size();++j)for(auto&t:input[j].second)if(t.v==v)possible.unite(t.b);
      if(possible.count()!=size[v])return;
      Rule next=residual;Bits nextCoverage=coverage;bool consistent=true;
      for(auto&t:input[at].second){
        if(t.v==v){nextCoverage.unite(t.b);continue;}
        auto it=std::lower_bound(next.begin(),next.end(),t.v,[](const Term&a,int b){return a.v<b;});
        if(it==next.end()||it->v!=t.v)next.insert(it,t);
        else {it->b.intersect(t.b);if(it->b.empty()){consistent=false;break;}}
      }
      if(consistent){chosen.push_back(static_cast<int>(at));visit(at+1,std::move(nextCoverage),std::move(next));chosen.pop_back();}
      if(!halted)visit(at+1,std::move(coverage),std::move(residual));
    };
    visit(0,Bits(size[v]),{});
  }
  double generationWork(int v) const {
    Bits coverage(size[v]);std::unordered_map<std::string,size_t> counts;
    for(int id:variableRules[v])if(active[id])for(const auto&t:rules[id])if(t.v==v){
      coverage.unite(t.b);++counts[t.b.key()];break;
    }
    if(coverage.count()!=size[v]||counts.size()<2)return -1;
    double work=0;
    for(const auto& item:counts)work+=std::log1p(double(item.second));
    return work;
  }
  void run(bool closure,const std::vector<int>*selectedVariables=nullptr){
    if(selectedVariables){
      std::fill(generatorAllowed.begin(),generatorAllowed.end(),0);
      for(int v:*selectedVariables)generatorAllowed[v]=1;
      for(size_t v=0;v<size.size();++v)if(!generatorAllowed[v])dirty[v]=0;
    }
    reduce();if(!closure)return;
    if(!reference){
      agendaUsed=true;agendaScoped=selectedVariables!=nullptr;
      while(!halted){
        if(!budget())break;
        int next=-1;double least=std::numeric_limits<double>::infinity();
        for(size_t v=0;v<size.size();++v)if(dirty[v]){
          double work=generationWork(int(v));
          if(work<least){least=work;next=int(v);}
        }
        if(next<0)break;
        dirty[next]=0;
        if(least<0)continue;
        auto before=insertions;
        // Fresh inputs include implications generated since the last pivot.
        auto inputs=variableRules[next];generate(next,inputs);
        if(halted){dirty[next]=1;break;}
        if(insertions!=before)reduce();
      }
      return;
    }
    bool change=true;while(change&&!halted){auto old=insertions;std::vector<std::vector<int>> index(size.size());for(size_t i=0;i<rules.size();++i)if(active[i])for(auto&t:rules[i])index[t.v].push_back(i);
      if(selectedVariables){for(int v:*selectedVariables){if(!budget())break;if(reference)generateReference(v,index[v]);else generate(v,index[v]);}}
      else {for(size_t v=0;v<size.size();++v){if(!budget())break;if(reference)generateReference(v,index[v]);else generate(v,index[v]);}}
      reduce();change=insertions!=old;}
  }
};
}

extern "C" SEXP rscia_check(SEXP data,SEXP edits,SEXP sz){auto sizes=ints(sz);auto rules=readRules(edits,sizes);SEXP dm=Rf_getAttrib(data,R_DimSymbol);int n=INTEGER(dm)[0],p=INTEGER(dm)[1];if(p!=int(sizes.size()))Rf_error("Incorrect data width");
  SEXP out=PROTECT(listNamed({"valid","violations","invalid","rule_counts","domain_counts"})),valid=PROTECT(Rf_allocVector(LGLSXP,n)),viol=PROTECT(Rf_allocVector(VECSXP,n)),inv=PROTECT(Rf_allocVector(VECSXP,n)),rc=PROTECT(Rf_allocVector(INTSXP,rules.size())),dc=PROTECT(Rf_allocVector(INTSXP,p));std::fill(INTEGER(rc),INTEGER(rc)+rules.size(),0);std::fill(INTEGER(dc),INTEGER(dc)+p,0);
  for(int i=0;i<n;++i){std::vector<int> bad,failed;for(int j=0;j<p;++j)if(INTEGER(data)[i+n*j]<=0){bad.push_back(j+1);INTEGER(dc)[j]++;}for(size_t k=0;k<rules.size();++k){bool fail=true;for(auto&t:rules[k])if(!t.b.has(INTEGER(data)[i+n*t.v]-1)){fail=false;break;}if(fail){failed.push_back(k+1);INTEGER(rc)[k]++;}}
    LOGICAL(valid)[i]=bad.empty()&&failed.empty();SEXP a=PROTECT(Rf_allocVector(INTSXP,failed.size())),b=PROTECT(Rf_allocVector(INTSXP,bad.size()));std::copy(failed.begin(),failed.end(),INTEGER(a));std::copy(bad.begin(),bad.end(),INTEGER(b));SET_VECTOR_ELT(viol,i,a);SET_VECTOR_ELT(inv,i,b);UNPROTECT(2);if((i&1023)==0)R_CheckUserInterrupt();}
  SET_VECTOR_ELT(out,0,valid);SET_VECTOR_ELT(out,1,viol);SET_VECTOR_ELT(out,2,inv);SET_VECTOR_ELT(out,3,rc);SET_VECTOR_ELT(out,4,dc);UNPROTECT(6);return out;
}
extern "C" SEXP rscia_solve(SEXP edits,SEXP sz,SEXP observed,SEXP allowed,SEXP costs,SEXP seconds,SEXP maxnodes,SEXP feasible){auto sizes=ints(sz),obs=ints(observed);for(auto&v:obs)--v;auto rules=readRules(edits,sizes);std::vector<double> c(sizes.size());for(size_t i=0;i<c.size();++i)c[i]=Rf_asLogical(feasible)?0:REAL(costs)[i];Solver solver(rules,sizes,obs,c,Rf_asReal(seconds),Rf_asReal(maxnodes),Rf_asLogical(feasible));std::vector<Bits> domains;for(size_t j=0;j<sizes.size();++j){Bits d(sizes[j]);SEXP a=VECTOR_ELT(allowed,j);for(R_xlen_t k=0;k<XLENGTH(a);++k){int v=INTEGER(a)[k]-1;if(v>=0&&v<sizes[j])d.set(v);}domains.push_back(std::move(d));}solver.search(std::move(domains),true);
  bool found=!solver.best.empty()||sizes.empty();bool optimal=found&&(!solver.halted||solver.bestCost<=solver.rootBound+1e-10);std::string status=found?(optimal?"optimal":"feasible"):(solver.halted?"unknown":"infeasible");SEXP out=PROTECT(listNamed({"status","solution","objective","lower_bound","nodes","elapsed"}));SET_VECTOR_ELT(out,0,Rf_mkString(status.c_str()));SEXP sol=PROTECT(Rf_allocVector(INTSXP,found?sizes.size():0));if(found)for(size_t i=0;i<sizes.size();++i)INTEGER(sol)[i]=solver.best[i]+1;SET_VECTOR_ELT(out,1,sol);SET_VECTOR_ELT(out,2,Rf_ScalarReal(found?solver.bestCost:NA_REAL));SET_VECTOR_ELT(out,3,Rf_ScalarReal(optimal?solver.bestCost:solver.rootBound));SET_VECTOR_ELT(out,4,Rf_ScalarReal(double(solver.nodes)));SET_VECTOR_ELT(out,5,Rf_ScalarReal(elapsed(solver.start)));UNPROTECT(2);return out;
}
static SEXP derivationResult(Deriver& d,bool closure){size_t n=0;for(char a:d.active)n+=a;
  SEXP out=PROTECT(listNamed({"rules","ids","parents","generators","operations","complete","reason","nodes","elapsed","created","input_indices","pending_variables","derivation_strategy"})),rr=PROTECT(Rf_allocVector(VECSXP,n)),ids=PROTECT(Rf_allocVector(INTSXP,n)),pp=PROTECT(Rf_allocVector(VECSXP,d.rules.size())),gg=PROTECT(Rf_allocVector(INTSXP,d.rules.size())),ops=PROTECT(Rf_allocVector(STRSXP,d.rules.size())),origin=PROTECT(Rf_allocVector(INTSXP,d.rules.size()));size_t at=0;for(size_t i=0;i<d.rules.size();++i){if(d.active[i]){SEXP r=PROTECT(writeRule(d.rules[i]));SET_VECTOR_ELT(rr,at,r);INTEGER(ids)[at++]=i+1;UNPROTECT(1);}SEXP a=PROTECT(Rf_allocVector(INTSXP,d.parents[i].size()));std::copy(d.parents[i].begin(),d.parents[i].end(),INTEGER(a));SET_VECTOR_ELT(pp,i,a);UNPROTECT(1);INTEGER(gg)[i]=d.generator[i]+1;INTEGER(origin)[i]=d.origin[i];SET_STRING_ELT(ops,i,Rf_mkChar(d.kind[i].c_str()));}
  SET_VECTOR_ELT(out,0,rr);SET_VECTOR_ELT(out,1,ids);SET_VECTOR_ELT(out,2,pp);SET_VECTOR_ELT(out,3,gg);SET_VECTOR_ELT(out,4,ops);SET_VECTOR_ELT(out,5,Rf_ScalarLogical(!d.halted&&closure));SET_VECTOR_ELT(out,6,Rf_mkString(d.reason.c_str()));SET_VECTOR_ELT(out,7,Rf_ScalarReal(double(d.nodes)));SET_VECTOR_ELT(out,8,Rf_ScalarReal(elapsed(d.start)));SET_VECTOR_ELT(out,9,Rf_ScalarInteger(d.rules.size()));SET_VECTOR_ELT(out,10,origin);
  std::vector<int> pending;for(size_t v=0;v<d.dirty.size();++v)if(d.dirty[v])pending.push_back(int(v)+1);
  SEXP todo=PROTECT(Rf_allocVector(INTSXP,pending.size()));std::copy(pending.begin(),pending.end(),INTEGER(todo));
  SET_VECTOR_ELT(out,11,todo);SET_VECTOR_ELT(out,12,Rf_mkString(d.agendaUsed?(d.agendaScoped?"agenda_scope":"agenda"):(d.reference?"reference":"subset_or_reduction")));
  UNPROTECT(8);return out;
}
extern "C" SEXP rscia_derive(SEXP edits,SEXP sz,SEXP closure,SEXP maxedits,SEXP maxnodes,SEXP seconds){auto size=ints(sz);auto rules=readRules(edits,size);Deriver d(size,Rf_asReal(maxedits),Rf_asReal(maxnodes),Rf_asReal(seconds));for(size_t i=0;i<rules.size();++i)d.add(rules[i],{},-1,"explicit",i+1);d.run(Rf_asLogical(closure));return derivationResult(d,Rf_asLogical(closure));}
extern "C" SEXP rscia_derive_subset(SEXP edits,SEXP sz,SEXP variables,SEXP maxedits,SEXP maxnodes,SEXP seconds,SEXP maxcreated){
  auto size=ints(sz);auto vars=ints(variables);for(int&v:vars){--v;if(v<0||v>=int(size.size()))Rf_error("Invalid derivation variable");}
  auto rules=readRules(edits,size);Deriver d(size,Rf_asReal(maxedits),Rf_asReal(maxnodes),Rf_asReal(seconds),Rf_asReal(maxcreated));
  for(size_t i=0;i<rules.size();++i)d.add(rules[i],{},-1,"explicit",i+1);
  d.run(true,&vars);return derivationResult(d,true);
}
extern "C" SEXP rscia_donors(SEXP edits,SEXP sz,SEXP observed,SEXP donors,SEXP selected,SEXP ids){
  auto sizes=ints(sz),obs=ints(observed);auto rules=readRules(edits,sizes);
  std::vector<char> change(sizes.size(),0);for(int j:ints(selected))change[j-1]=1;
  int nr=INTEGER(Rf_getAttrib(donors,R_DimSymbol))[0];bool invalid=false;
  for(size_t j=0;j<sizes.size();++j)if(!change[j]&&obs[j]<=0)invalid=true;
  std::vector<Rule> residual;
  for(auto&r:rules){bool possible=true;Rule next;for(auto&t:r){if(change[t.v])next.push_back(t);else if(!t.b.has(obs[t.v]-1)){possible=false;break;}}if(possible)residual.push_back(std::move(next));}
  SEXP out=PROTECT(listNamed({"valid","distance"})),valid=PROTECT(Rf_allocVector(LGLSXP,XLENGTH(ids))),dist=PROTECT(Rf_allocVector(INTSXP,XLENGTH(ids)));
  for(R_xlen_t i=0;i<XLENGTH(ids);++i){int row=INTEGER(ids)[i]-1;if(row<0||row>=nr)Rf_error("Invalid donor row");bool good=!invalid;int distance=0;
    for(size_t j=0;j<sizes.size();++j)if(!change[j])distance+=INTEGER(donors)[row+nr*j]!=obs[j];
    if(good)for(auto&r:residual){bool fail=true;for(auto&t:r)if(!t.b.has(INTEGER(donors)[row+nr*t.v]-1)){fail=false;break;}if(fail){good=false;break;}}
    LOGICAL(valid)[i]=good;INTEGER(dist)[i]=distance;
  }SET_VECTOR_ELT(out,0,valid);SET_VECTOR_ELT(out,1,dist);UNPROTECT(3);return out;
}
// Substitute immutable values before deriving. Contexts with the same residual
// rule set share one template, even when their observed separator codes differ.
extern "C" SEXP rscia_condition(SEXP edits,SEXP sz,SEXP data,SEXP fixed,
                                SEXP maxgroups,SEXP maxrules) {
  auto sizes=ints(sz);auto rules=readRules(edits,sizes);
  auto fixedVars=ints(fixed);std::vector<char> immutable(sizes.size(),0);
  for(int v:fixedVars){if(v<1||v>int(sizes.size()))Rf_error("Invalid fixed variable");immutable[v-1]=1;}
  SEXP dimensions=Rf_getAttrib(data,R_DimSymbol);
  int n=INTEGER(dimensions)[0],p=INTEGER(dimensions)[1];
  if(p!=int(sizes.size()))Rf_error("Incorrect conditional data width");
  double groupLimit=Rf_asReal(maxgroups),ruleLimit=Rf_asReal(maxrules);
  Clock::time_point start=Clock::now();
  std::unordered_map<std::string,int> contexts,signatures;
  std::vector<std::vector<Rule>> templates;
  std::vector<int> assignment(n,0);size_t stored=0;int limited=0;
  for(int row=0;row<n;++row) {
    if((row&255)==0)R_CheckUserInterrupt();
    std::string context;bool invalid=false;
    for(int v:fixedVars){int code=INTEGER(data)[row+n*(v-1)];
      invalid|=code<=0;context.append(reinterpret_cast<const char*>(&code),sizeof(int));}
    if(invalid)continue;
    auto known=contexts.find(context);
    if(known!=contexts.end()){assignment[row]=known->second;limited+=known->second<0;continue;}
    std::vector<std::pair<std::string,Rule>> residual;
    for(auto&r:rules) {
      bool possible=true;Rule next;
      for(auto&t:r) {
        if(immutable[t.v]){if(!t.b.has(INTEGER(data)[row+n*t.v]-1)){possible=false;break;}}
        else next.push_back(t);
      }
      if(possible) {
        if(next.empty()){residual.clear();residual.push_back({"",Rule{}});break;}
        residual.push_back({ruleKey(next),std::move(next)});
      }
    }
    std::sort(residual.begin(),residual.end(),[](const auto&a,const auto&b){return a.first<b.first;});
    residual.erase(std::unique(residual.begin(),residual.end(),[](const auto&a,const auto&b){return a.first==b.first;}),residual.end());
    std::string signature;int count=int(residual.size());
    signature.append(reinterpret_cast<const char*>(&count),sizeof(int));
    for(auto&r:residual){int length=int(r.first.size());signature.append(reinterpret_cast<const char*>(&length),sizeof(int));signature+=r.first;}
    auto existing=signatures.find(signature);int id;
    if(existing!=signatures.end())id=existing->second;
    else if(templates.size()>=groupLimit||stored+residual.size()>ruleLimit){id=-1;++limited;}
    else {
      id=int(templates.size())+1;std::vector<Rule> next;
      for(auto&r:residual)next.push_back(std::move(r.second));
      stored+=next.size();templates.push_back(std::move(next));signatures[signature]=id;
    }
    contexts[context]=id;assignment[row]=id;
  }
  SEXP out=PROTECT(listNamed({"group","rules","context_count","elapsed","limited_rows","stored_rules"}));
  SEXP groups=PROTECT(Rf_allocVector(INTSXP,n));std::copy(assignment.begin(),assignment.end(),INTEGER(groups));
  SEXP models=PROTECT(Rf_allocVector(VECSXP,templates.size()));
  for(size_t i=0;i<templates.size();++i) {
    SEXP rs=PROTECT(Rf_allocVector(VECSXP,templates[i].size()));
    for(size_t j=0;j<templates[i].size();++j){SEXP rule=PROTECT(writeRule(templates[i][j]));SET_VECTOR_ELT(rs,j,rule);UNPROTECT(1);}
    SET_VECTOR_ELT(models,i,rs);UNPROTECT(1);
  }
  SET_VECTOR_ELT(out,0,groups);SET_VECTOR_ELT(out,1,models);
  SET_VECTOR_ELT(out,2,Rf_ScalarInteger(contexts.size()));SET_VECTOR_ELT(out,3,Rf_ScalarReal(elapsed(start)));
  SET_VECTOR_ELT(out,4,Rf_ScalarInteger(limited));SET_VECTOR_ELT(out,5,Rf_ScalarReal(double(stored)));
  UNPROTECT(3);return out;
}

extern "C" SEXP rscia_fh_derive(SEXP edits,SEXP sz,SEXP seconds,SEXP maxedits,SEXP maxcreated,SEXP method) {
  auto size=ints(sz);auto rules=readRules(edits,size);
  Deriver d(size,Rf_asReal(maxedits),std::numeric_limits<double>::infinity(),Rf_asReal(seconds),Rf_asReal(maxcreated));
  d.reference=std::string(CHAR(Rf_asChar(method)))=="reference";
  for(size_t i=0;i<rules.size();++i)d.add(rules[i],{},-1,"explicit",i+1);
  d.run(true);return derivationResult(d,true);
}
// Only the package's own saved active antichain is passed here. Rebuilding
// its indexes needs no pairwise containment tests. New implications still
// undergo the ordinary full FH generation, reduction and fixed-point check.
extern "C" SEXP rscia_fh_derive_resume(SEXP edits,SEXP sz,SEXP seconds,SEXP maxedits,SEXP maxcreated,SEXP method,SEXP pending) {
  auto size=ints(sz);auto rules=readRules(edits,size);
  Deriver d(size,Rf_asReal(maxedits),std::numeric_limits<double>::infinity(),Rf_asReal(seconds),Rf_asReal(maxcreated));
  d.reference=std::string(CHAR(Rf_asChar(method)))=="reference";
  d.fastInputs=true;
  for(size_t i=0;i<rules.size();++i)d.add(rules[i],{},-1,"explicit",i+1);
  d.fastInputs=false;
  if(!Rf_isNull(pending)){
    std::fill(d.dirty.begin(),d.dirty.end(),0);
    for(int v:ints(pending)){if(v<1||v>int(size.size()))Rf_error("Invalid resumed FH pivot");d.dirty[v-1]=1;}
  }
  d.run(true);return derivationResult(d,true);
}
extern "C" SEXP rscia_fh_derive_scope(SEXP edits,SEXP sz,SEXP seconds,SEXP maxedits,SEXP maxcreated,SEXP method,SEXP variables,SEXP fast,SEXP pending) {
  auto size=ints(sz),vars=ints(variables);auto rules=readRules(edits,size);
  for(int&v:vars){--v;if(v<0||v>=int(size.size()))Rf_error("Invalid symbolic FH generator");}
  Deriver d(size,Rf_asReal(maxedits),std::numeric_limits<double>::infinity(),Rf_asReal(seconds),Rf_asReal(maxcreated));
  d.reference=std::string(CHAR(Rf_asChar(method)))=="reference";
  d.fastInputs=Rf_asLogical(fast)==TRUE;
  for(size_t i=0;i<rules.size();++i)d.add(rules[i],{},-1,"explicit",i+1);
  d.fastInputs=false;
  if(!Rf_isNull(pending)){
    std::fill(d.dirty.begin(),d.dirty.end(),0);
    for(int v:ints(pending)){if(v<1||v>int(size.size()))Rf_error("Invalid symbolic resumed FH pivot");d.dirty[v-1]=1;}
  }
  d.run(true,&vars);return derivationResult(d,true);
}
extern "C" SEXP rscia_fh_cover(SEXP input,SEXP nv,SEXP eligible,SEXP weight,SEXP method,SEXP seconds,SEXP nodes,SEXP seed) {
  int p=Rf_asInteger(nv);std::vector<std::vector<int>> edges;
  for(R_xlen_t i=0;i<XLENGTH(input);++i){auto e=ints(VECTOR_ELT(input,i));for(int&v:e){--v;if(v<0||v>=p)Rf_error("Invalid cover variable");}edges.push_back(std::move(e));}
  std::vector<char> allowed(p);std::vector<double> costs(p);
  for(int j=0;j<p;++j){allowed[j]=LOGICAL(eligible)[j];costs[j]=REAL(weight)[j];}
  double nodeLimit=Rf_asReal(nodes);
  uint64_t limit=std::isfinite(nodeLimit)&&nodeLimit<1.8e19?static_cast<uint64_t>(nodeLimit):std::numeric_limits<uint64_t>::max();
  auto z=rscia_fh::cover(edges,p,allowed,costs,std::string(CHAR(Rf_asChar(method)))=="legacy_greedy",Rf_asReal(seconds),limit,Rf_asInteger(seed),[](){R_CheckUserInterrupt();});
  SEXP out=PROTECT(listNamed({"status","selected","objective","lower_bound","elapsed","nodes","rng_state"}));
  SEXP selected=PROTECT(Rf_allocVector(INTSXP,z.selected.size()));
  for(size_t j=0;j<z.selected.size();++j)INTEGER(selected)[j]=z.selected[j]+1;
  SET_VECTOR_ELT(out,0,Rf_mkString(z.status.c_str()));SET_VECTOR_ELT(out,1,selected);
  SET_VECTOR_ELT(out,2,Rf_ScalarReal(z.cost));SET_VECTOR_ELT(out,3,Rf_ScalarReal(z.lower));
  SET_VECTOR_ELT(out,4,Rf_ScalarReal(z.seconds));SET_VECTOR_ELT(out,5,Rf_ScalarReal(double(z.nodes)));
  SET_VECTOR_ELT(out,6,Rf_ScalarInteger(z.seed));UNPROTECT(2);return out;
}
extern "C" SEXP rscia_fh_randu(SEXP seed) {
  int32_t state=Rf_asInteger(seed);double u=rscia_fh::randu(state);
  SEXP out=PROTECT(listNamed({"uniform","state"}));
  SET_VECTOR_ELT(out,0,Rf_ScalarReal(u));SET_VECTOR_ELT(out,1,Rf_ScalarInteger(state));UNPROTECT(1);return out;
}


extern "C" SEXP rscia_fh_record(SEXP input,SEXP sz,SEXP observed,SEXP fix,SEXP weight,SEXP method,SEXP seconds,SEXP nodes,SEXP seed) {
  auto sizes=ints(sz),obs=ints(observed),fixity=ints(fix);auto rules=readRules(input,sizes);
  int p=static_cast<int>(sizes.size());std::vector<std::vector<int>> edges;
  for(auto&r:rules){bool fail=true;std::vector<int> e;for(auto&t:r){e.push_back(t.v);if(!t.b.has(obs[t.v]-1))fail=false;}if(fail)edges.push_back(std::move(e));}
  for(int j=0;j<p;++j)if(obs[j]<=0)edges.push_back({j});
  std::vector<double> costs(p);for(int j=0;j<p;++j)costs[j]=REAL(weight)[j];
  std::vector<int> levels={0};for(int f:fixity)if(f<9)levels.push_back(f);
  std::sort(levels.begin(),levels.end());levels.erase(std::unique(levels.begin(),levels.end()),levels.end());
  int level=0;bool legacy=std::string(CHAR(Rf_asChar(method)))=="legacy_greedy";
  // Original INSMIN visits even missing intermediate fixity levels. Failed
  // attempts at those levels consume RANDU draws and affect later tie choices.
  if(legacy){int maximum=levels.back();levels.resize(maximum+1);std::iota(levels.begin(),levels.end(),0);}
  double nodeLimit=Rf_asReal(nodes);uint64_t limit=std::isfinite(nodeLimit)&&nodeLimit<1.8e19?static_cast<uint64_t>(nodeLimit):std::numeric_limits<uint64_t>::max();
  auto start=Clock::now();rscia_fh::Answer z;z.seed=Rf_asInteger(seed);
  for(int f:levels){level=f;std::vector<char> eligible(p);for(int j=0;j<p;++j)eligible[j]=fixity[j]<=level;
    z=rscia_fh::cover(edges,p,eligible,costs,legacy,std::max(0.0,Rf_asReal(seconds)-elapsed(start)),limit,z.seed,[](){R_CheckUserInterrupt();});
    if(z.status!="infeasible")break;
  }
  SEXP out=PROTECT(listNamed({"status","selected","objective","lower_bound","elapsed","nodes","rng_state","level"}));
  SEXP selected=PROTECT(Rf_allocVector(INTSXP,z.selected.size()));for(size_t j=0;j<z.selected.size();++j)INTEGER(selected)[j]=z.selected[j]+1;
  SET_VECTOR_ELT(out,0,Rf_mkString(z.status.c_str()));SET_VECTOR_ELT(out,1,selected);SET_VECTOR_ELT(out,2,Rf_ScalarReal(z.cost));
  SET_VECTOR_ELT(out,3,Rf_ScalarReal(z.lower));SET_VECTOR_ELT(out,4,Rf_ScalarReal(elapsed(start)));SET_VECTOR_ELT(out,5,Rf_ScalarReal(double(z.nodes)));
  SET_VECTOR_ELT(out,6,Rf_ScalarInteger(z.seed));SET_VECTOR_ELT(out,7,Rf_ScalarInteger(level));UNPROTECT(2);return out;
}
extern "C" SEXP rscia_fh_context(SEXP edits,SEXP sz,SEXP observed,SEXP selected) {
  auto sizes=ints(sz),obs=ints(observed);auto rules=readRules(edits,sizes);std::vector<char> change(sizes.size(),0);
  for(int v:ints(selected))change[v-1]=1;
  std::vector<Bits> compatible;for(int n:sizes)compatible.emplace_back(n,true);
  SEXP out=PROTECT(listNamed({"active","compatible"})),active=PROTECT(Rf_allocVector(LGLSXP,rules.size()));
  for(size_t k=0;k<rules.size();++k){bool needed=true;for(auto&t:rules[k])if(!change[t.v]&&!t.b.has(obs[t.v]-1)){needed=false;break;}
    LOGICAL(active)[k]=needed;
    if(needed)for(auto&t:rules[k])if(!change[t.v])compatible[t.v].intersect(t.b);
  }
  SEXP allowed=PROTECT(Rf_allocVector(VECSXP,sizes.size()));
  for(size_t j=0;j<sizes.size();++j){SEXP codes=PROTECT(Rf_allocVector(INTSXP,compatible[j].count()));int at=0;
    for(int c=0;c<sizes[j];++c)if(compatible[j].has(c))INTEGER(codes)[at++]=c+1;
    SET_VECTOR_ELT(allowed,j,codes);UNPROTECT(1);
  }
  SET_VECTOR_ELT(out,0,active);SET_VECTOR_ELT(out,1,allowed);UNPROTECT(3);return out;
}
extern "C" SEXP rscia_fh_allowed(SEXP edits,SEXP sz,SEXP active,SEXP remaining,SEXP variable) {
  auto sizes=ints(sz);auto rules=readRules(edits,sizes);int v=Rf_asInteger(variable)-1;
  std::vector<char> mutableVars(sizes.size(),0);for(int j:ints(remaining))mutableVars[j-1]=1;
  Bits allowed(sizes[v],true);
  for(size_t k=0;k<rules.size();++k)if(LOGICAL(active)[k]) {
    const Bits* forbidden=nullptr;bool other=false;
    for(auto&t:rules[k]){if(t.v==v)forbidden=&t.b;else if(mutableVars[t.v])other=true;}
    if(forbidden&&!other)allowed.subtract(*forbidden);
  }
  SEXP out=PROTECT(Rf_allocVector(INTSXP,allowed.count()));int at=0;
  for(int c=0;c<sizes[v];++c)if(allowed.has(c))INTEGER(out)[at++]=c+1;
  UNPROTECT(1);return out;
}
extern "C" SEXP rscia_fh_donor(SEXP donors,SEXP ids,SEXP constraints,SEXP usage,SEXP maximum,SEXP cursor,SEXP matchvar,SEXP matchcodes) {
  SEXP dim=Rf_getAttrib(donors,R_DimSymbol);int nr=INTEGER(dim)[0],p=INTEGER(dim)[1],n=XLENGTH(ids),pos=Rf_asInteger(cursor);
  int match=Rf_asInteger(matchvar)-1,fallback=-1,fallbackPos=0;
  std::vector<std::pair<int,std::vector<int>>> checks;
  for(int j=0;j<p;++j)if(VECTOR_ELT(constraints,j)!=R_NilValue)checks.push_back({j,ints(VECTOR_ELT(constraints,j))});
  auto matching=ints(matchcodes);int answer=NA_INTEGER;
  for(int k=0;k<n;++k){pos=pos%n+1;int row=INTEGER(ids)[pos-1]-1;bool valid=REAL(usage)[row]<Rf_asReal(maximum);
    if(valid)for(auto&c:checks){int code=INTEGER(donors)[row+nr*c.first];if(std::find(c.second.begin(),c.second.end(),code)==c.second.end()){valid=false;break;}}
    if(!valid)continue;
    if(match>=0&&std::find(matching.begin(),matching.end(),INTEGER(donors)[row+nr*match])==matching.end()){
      if(fallback<0){fallback=row;fallbackPos=pos;}continue;
    }
    answer=row+1;break;
  }
  if(answer==NA_INTEGER&&fallback>=0){answer=fallback+1;pos=fallbackPos;}
  SEXP out=PROTECT(Rf_allocVector(INTSXP,2));INTEGER(out)[0]=answer;INTEGER(out)[1]=pos;UNPROTECT(1);return out;
}

static const R_CallMethodDef callMethods[]={{"rscia_fh_record",(DL_FUNC)&rscia_fh_record,9},{"rscia_fh_context",(DL_FUNC)&rscia_fh_context,4},{"rscia_fh_allowed",(DL_FUNC)&rscia_fh_allowed,5},{"rscia_fh_donor",(DL_FUNC)&rscia_fh_donor,8},{"rscia_fh_cover",(DL_FUNC)&rscia_fh_cover,8},{"rscia_fh_randu",(DL_FUNC)&rscia_fh_randu,1},{"rscia_fh_derive",(DL_FUNC)&rscia_fh_derive,6},{"rscia_fh_derive_resume",(DL_FUNC)&rscia_fh_derive_resume,7},{"rscia_fh_derive_scope",(DL_FUNC)&rscia_fh_derive_scope,9},{"rscia_check",(DL_FUNC)&rscia_check,3},{"rscia_solve",(DL_FUNC)&rscia_solve,8},{"rscia_derive",(DL_FUNC)&rscia_derive,6},{"rscia_derive_subset",(DL_FUNC)&rscia_derive_subset,7},{"rscia_donors",(DL_FUNC)&rscia_donors,6},{"rscia_condition",(DL_FUNC)&rscia_condition,6},{NULL,NULL,0}};
extern "C" void R_init_ReSCIA(DllInfo*dll){R_registerRoutines(dll,NULL,callMethods,NULL,NULL);R_useDynamicSymbols(dll,FALSE);}
