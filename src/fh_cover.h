#ifndef ReSCIA_FH_COVER_HPP
#define ReSCIA_FH_COVER_HPP
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <functional>
#include <limits>
#include <numeric>
#include <string>
#include <vector>

namespace rscia_fh {
// Reproduce INTEGER*4 overflow and REAL*4 arithmetic in the supplied RANDU.
// The constant 2147433647 (rather than 2147483647) is in the supplied source.
inline double randu(int32_t& seed) {
  uint32_t bits=static_cast<uint32_t>(seed)*uint32_t(65539);
  int64_t value=bits>=uint32_t(2147483648u)?int64_t(bits)-4294967296LL:int64_t(bits);
  if(value<0)value+=2147433648LL;
  seed=static_cast<int32_t>(value);
  float uniform=static_cast<float>(seed);
  uniform*=0.4656613E-9f;
  return static_cast<double>(uniform);
}
struct Answer {
  std::string status="unknown";
  std::vector<int> selected;
  double cost=std::numeric_limits<double>::quiet_NaN(),lower=0,seconds=0;
  uint64_t nodes=0;
  int32_t seed=15478327;
};
inline Answer cover(const std::vector<std::vector<int>>& source,int p,
                    const std::vector<char>& allowed,const std::vector<double>& weights,
                    bool legacy,double seconds,uint64_t maxNodes,int32_t seed,
                    const std::function<void()>& interrupt=[](){}) {
  using Clock=std::chrono::steady_clock;
  auto start=Clock::now();
  Answer out;out.seed=seed;
  auto elapsed=[&](){return std::chrono::duration<double>(Clock::now()-start).count();};
  std::vector<std::vector<int>> edges;
  for(auto e:source) {
    e.erase(std::remove_if(e.begin(),e.end(),[&](int v){return !allowed[v];}),e.end());
    std::sort(e.begin(),e.end());e.erase(std::unique(e.begin(),e.end()),e.end());
    if(e.empty()&&!legacy){out.status="infeasible";return out;}
    edges.push_back(std::move(e));
  }
  if(edges.empty()){out.status="optimal";out.cost=0;return out;}
  auto greedy=[&](bool fortran,std::vector<int>& chosen)->bool {
    std::vector<char> covered(edges.size(),0),used(p,0);
    size_t remaining=edges.size();
    while(remaining) {
      if(elapsed()>=seconds){return false;}
      std::vector<int> gains(p,0),ties;
      for(size_t k=0;k<edges.size();++k)if(!covered[k])for(int v:edges[k])++gains[v];
      double best=-1;
      for(int v=0;v<p;++v)if(allowed[v]&&!used[v]&&gains[v]) {
        double score=fortran?double(gains[v]):gains[v]/weights[v];
        if(score>best+1e-12){best=score;ties.assign(1,v);}
        else if(std::abs(score-best)<=1e-12)ties.push_back(v);
      }
      if(ties.empty())return false;
      int v=ties[0];
      if(fortran&&ties.size()>1) {
        double u=randu(out.seed);
        if(u<0) {out.status="randu_out_of_range";return false;}
        size_t at=u>=1?ties.size()-1:static_cast<size_t>(ties.size()*u);
        v=ties[at];
      }
      chosen.push_back(v);used[v]=1;
      for(size_t k=0;k<edges.size();++k)if(!covered[k]&&std::binary_search(edges[k].begin(),edges[k].end(),v)) {
        covered[k]=1;--remaining;
      }
    }
    return true;
  };
  if(legacy) {
    bool found=greedy(true,out.selected);
    if(found){out.cost=0;for(int v:out.selected)out.cost+=weights[v];out.status="feasible";}
    else if(out.status!="randu_out_of_range"&&elapsed()<seconds)out.status="infeasible";
    out.seconds=elapsed();return out;
  }
  // Superset edges are redundant for exact covering. Do not remove them in
  // legacy INSMIN: their multiplicities change greedy choices.
  std::sort(edges.begin(),edges.end(),[](const auto&a,const auto&b){return a.size()!=b.size()?a.size()<b.size():a<b;});
  std::vector<std::vector<int>> reduced;
  for(auto&e:edges) {
    bool redundant=false;
    for(auto&r:reduced)if(std::includes(e.begin(),e.end(),r.begin(),r.end())){redundant=true;break;}
    if(!redundant)reduced.push_back(e);
  }
  edges.swap(reduced);
  std::vector<int> best;
  double upper=std::numeric_limits<double>::infinity();
  if(greedy(false,best)){upper=0;for(int v:best)upper+=weights[v];}
  bool halted=false;
  std::vector<int> selected;
  auto lower=[&](const std::vector<char>& hit,const std::vector<char>& excluded)->double {
    std::vector<char> used(p,0);double bound=0;
    for(size_t k=0;k<edges.size();++k)if(!hit[k]) {
      bool disjoint=true,any=false;double minimum=std::numeric_limits<double>::infinity();
      for(int v:edges[k])if(!excluded[v]){any=true;disjoint=disjoint&&!used[v];minimum=std::min(minimum,weights[v]);}
      if(!any)return std::numeric_limits<double>::infinity();
      if(disjoint){bound+=minimum;for(int v:edges[k])if(!excluded[v])used[v]=1;}
    }
    return bound;
  };
  out.lower=lower(std::vector<char>(edges.size(),0),std::vector<char>(p,0));
  std::function<void(std::vector<char>,std::vector<char>,double)> search;
  search=[&](std::vector<char> hit,std::vector<char> excluded,double cost) {
    if(elapsed()>=seconds||out.nodes>=maxNodes){halted=true;return;}
    ++out.nodes;if((out.nodes&1023)==0)interrupt();
    double lb=lower(hit,excluded);
    if(cost+lb>=upper-1e-10)return;
    int edge=-1;size_t fewest=static_cast<size_t>(p)+1;
    for(size_t k=0;k<edges.size();++k)if(!hit[k]) {
      size_t count=0;for(int v:edges[k])count+=!excluded[v];
      if(count<fewest){fewest=count;edge=static_cast<int>(k);}
    }
    if(edge<0){upper=cost;best=selected;return;}
    if(!fewest)return;
    std::vector<int> candidates;
    for(int v:edges[edge])if(!excluded[v])candidates.push_back(v);
    auto score=[&](int v){int gain=0;for(size_t k=0;k<edges.size();++k)if(!hit[k]&&std::binary_search(edges[k].begin(),edges[k].end(),v))++gain;return gain/weights[v];};
    std::stable_sort(candidates.begin(),candidates.end(),[&](int a,int b){return score(a)>score(b);});
    for(int v:candidates) {
      auto next=hit;
      for(size_t k=0;k<edges.size();++k)if(std::binary_search(edges[k].begin(),edges[k].end(),v))next[k]=1;
      selected.push_back(v);search(std::move(next),excluded,cost+weights[v]);selected.pop_back();
      excluded[v]=1;
      if(halted||upper<=out.lower+1e-10)return;
    }
  };
  search(std::vector<char>(edges.size(),0),std::vector<char>(p,0),0);
  if(std::isfinite(upper)) {
    out.selected=best;out.cost=upper;
    out.status=(!halted||upper<=out.lower+1e-10)?"optimal":"feasible";
    if(out.status=="optimal")out.lower=upper;
  } else out.status=halted?"unknown":"infeasible";
  out.seconds=elapsed();return out;
}
}
#endif
