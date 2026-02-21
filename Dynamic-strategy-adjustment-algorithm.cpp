#include<bits/stdc++.h>
using namespace std;
bool debug=true;
double q1=0.9,q2=0.1;//初始权重

struct task//任务
{
	int id;
	double w,c;//工作量 到达时间
	string type;//模型类型
};

struct server//服务器
{
	int id;//编号
	double v,p,nt;//速度 功率 下次可用的时间
};

map<string,double> q;//功耗系数
//用map方便拓展模型数量

struct win//时间窗口
{
	double r;//到达率
};

struct ans//模拟结果
{
	double t,e,s;
};

//读入服务器参数
vector<server> readserver(string& name)
{
	vector<server> sv;
	ifstream file(name.c_str());
	if(!file.is_open())
	{
		cout<<"读入服务器文件错误"<<endl;
		return sv;
	}
	string line;
	while(getline(file,line))
	{
		if(line.empty()) continue;
		stringstream ss(line);
		string temp;
		vector<string> str;
		while(getline(ss,temp,',')) str.push_back(temp);
		if(str.size()<3) continue;
		server s;
		s.id=atoi(str[0].c_str());
		s.v=atof(str[1].c_str());
		s.p=atof(str[2].c_str())*1000000;
		s.nt=0.0;
		sv.push_back(s);
	}
	file.close();
	if(debug) cout<<"已读入服务器数量："<<sv.size()<<endl;
	return sv;
}

//读入任务参数
vector<task> readtask(string& name,int n)
{
	vector<task> tk;
	ifstream file(name.c_str());
	if(!file.is_open())
	{
		cout<<"读入任务文件错误"<<endl;
		return tk;
	}
	string line;
	double first=-1;
	while(getline(file,line))
	{
		if(line.empty()) continue;
		if(n>0 && tk.size()>=(int)n) break;
		stringstream ss(line);
		string temp;
		vector<string> str;
		while(getline(ss,temp,',')) str.push_back(temp);
		if(str.size()<3) continue;
		if(first<0) first=atof(str[0].c_str());
		task tt;
		tt.id=tk.size()+1;
		tt.w=atof(str[2].c_str());
		tt.type=str[1];
		tt.c=(atof(str[0].c_str())-first)/1000.0;
		tk.push_back(tt);
	}
	file.close();
	if(debug) cout<<"已读入任务数量："<<tk.size()<<endl;
	return tk;
}

bool cmp(task& a,task& b)
{
	return a.c<b.c;
}
	
	
//提取窗口特征
win ext(vector<task>& tasks,double size)
{
	win feat;
	int n=tasks.size();
	if(n==0)
	{
		feat.r=0;
		return feat;
	}
	feat.r=n*3600.0/size;
	return feat;
}

//策略选择器
char choose(win& f,double high,double low)
{
	if(f.r>high) return 'B';
	else if(f.r<low) return 'A';
	else return 'C';
}

//分配算法
//每个任务的完成时间，总能耗，总排队时间，总执行时间
pair< pair< vector<double>,double> , pair<double,double> > allo
(vector<task>& wt,vector<server>& svs,char choo,double ct)
{
	vector<double> ft(wt.size());
	double energy=0.0,wait=0.0,runt=0.0;
	for(int i=0;i<wt.size();i++)
	{
		task& tk=wt[i];
		double qq=q.count(tk.type)?q[tk.type]:q["default"];
		int n=svs.size();
		vector<double> exec(n); 
        vector<double> start(n);  
        vector<double> finish(n); 
        vector<double> ener(n);   
		for(int j=0;j<n;j++)
		{
			exec[j]=tk.w/svs[j].v;
			start[j]=max(svs[j].nt,tk.c);
			finish[j]=start[j]+exec[j];
			ener[j]=exec[j]*qq*svs[j].p;
		}
		int best=-1;
		double sc=1.8e300;
		
		if(choo=='A')
		{
			for(int j=0;j<n;j++)
				if(ener[j]<sc)
				{
					sc=ener[j];
					best=j;
				}
		}
			
		else if(choo=='B')
		{
			best=0;
			for(int j=0;j<n;j++)
				if(finish[j]<sc)
				{
					sc=finish[j];
					best=j;
				}
		}
			
		else if(choo=='C')
		{
			double minener=*min_element(ener.begin(), ener.end());
            double maxener=*max_element(ener.begin(), ener.end());
            double minfinish=*min_element(finish.begin(), finish.end());
            double maxfinish=*max_element(finish.begin(), finish.end());
			if(maxener==minener) maxener=minener+1.0;
			if(maxfinish==minfinish) maxfinish=minfinish+1.0;
			for(int j=0;j<n;j++)
			{
				double enerj=(ener[j]-minener)/(maxener-minener);
				double finishj=(finish[j]-minfinish)/(maxfinish-minfinish);
				double scj=q1*enerj+q2*finishj;
				if(scj<sc)
				{
					sc=scj;
					best=j;
				}
			}
		}
		server& ss=svs[best];
		double exect=exec[best];
		double startt=start[best];
		double finisht=finish[best];
		ss.nt=finisht;
		ft[i]=finisht;
		energy+=ener[best];
		wait+=(startt-tk.c);
		runt+=exect;
	}
	return make_pair(make_pair(ft,energy),make_pair(wait,runt));
}

ans run(vector<task>& tk,vector<server>& svs,
double winsize,double high,double low,char choo)
{
	vector<server>sv=svs;
	double arr1=tk[0].c,time=tk[0].c,finish=0.0,energy=0.0,wait=0.0,runtime=0.0,n=0.0;
	int i=0;
	win pre;
	bool pd=false;
	while(i<tk.size())
	{
		double st=time;
		double en=st+winsize;
		vector<task> wintask;
		while(i<tk.size() && tk[i].c<en)
		{
			wintask.push_back(tk[i]);
			i++;
		}
		if(wintask.empty())
		{
			if(i<tk.size()) time=tk[i].c;
			else break;
			continue;
		}
		win feat=ext(wintask,winsize);
		char ch=choo;
		if(ch=='D')
		{
			if(!pd) ch='C';
			else ch=choose(pre,high,low);
		}
		pair<pair<vector<double>,double>,pair<double,double> > res=allo(wintask,sv,ch,st);
		vector<double> ft=res.first.first;     
        energy+=res.first.second;       
        wait+=res.second.first;       
        runtime+=res.second.second;
        n+=wintask.size();
        for(int j=0;j<ft.size();j++)
        	if(ft[j]>finish) finish=ft[j];
		pre=feat;
		pd=true;
		time=en;
	}
	double T=finish-arr1,avg=n>0?wait/n:0;
	ans re={T,energy,avg};
	return re;
}   

ans rr(vector<task>& tk,vector<server>& svs)
{
	vector<server> sv=svs;
	vector<task> copy=tk;
	sort(copy.begin(),copy.end(),cmp);
	double arr1=copy[0].c,wait=0.0,runtime=0.0,lf=0.0,energy=0.0;
	int id=0;
	for(int i=0;i<copy.size();i++)
	{
		task& tt=copy[i];
		server& ss=sv[id%sv.size()];
		double exec=tt.w/ss.v,start=max(ss.nt,tt.c);
		double finish=start+exec;
		ss.nt=finish;
		wait+=(start-tt.c);
		runtime+=exec;
		id++;
	}
	for(int i=0;i<sv.size();i++)
		if(sv[i].nt>lf) lf=sv[i].nt;
	double T=lf-arr1,avg=copy.size()>0?wait/copy.size():0;
	for(int i=0;i<sv.size();i++) sv[i].nt=0;
	id=0;
	for(int i=0;i<copy.size();i++)
	{
		task& tt=copy[i];
		server& ss=sv[id%sv.size()];
		double exec=tt.w/ss.v,start=max(ss.nt,tt.c);
		double finish=start+exec;
		ss.nt=finish;
		double qq=q.count(tt.type)?q[tt.type]:q["default"];
		energy+=exec*qq*ss.p;
		id++;
	}
	ans res={T,energy,avg};
	return res;
}

double per(vector<double> data,double p)
{
	if(data.empty()) return 0;
	sort(data.begin(),data.end());
	int n=data.size();
	double pos=p*(n-1);
	int id=(int)pos;
	double fr=pos-id;
	if(id+1<n) return data[id]*(1-fr)+data[id+1]*fr;
	else return data[id];
	
}

int main()
{
	q["GPT-4"]=1.0;
	q["ChatGPT"]=0.8;
	q["default"]=0.7;
	
	cout<<"请输入权重q1 q2（例： 0.9 0.1）: ";
	cin>>q1>>q2;
	
	//N过大的话代码要改成long long
	int n=0;
	cout<<"请输入任务数量N，若想全部读入，请输入-1：";
	cin>>n;
	cout<<endl;
	
	//文件读入，这里是相对路径，可改为绝对路径
	string serverfile="gpu_clusters.csv";
	string taskfile="BurstGPT_1.csv";
	
	vector<server>svs=readserver(serverfile);
	vector<task> tks=readtask(taskfile,n);
	sort(tks.begin(),tks.end(),cmp);
	
	double speed=10.0;
	cout<<"\n请输入服务器速度放缩因子（服务器速度将会全部除以放缩因子）： ";
	cin>>speed;
	for(int i=0;i<svs.size();i++)
		svs[i].v/=speed;
		
	double winsize=600.0;
	cout<<"请输入时间窗口长度(s)：";
	cin>>winsize;
	
	vector<double> rate;
	{
		int i=0;
		double cur=tks[0].c;
		while(i<tks.size())
		{
			double end=cur+winsize;
			vector<task> wi;
			while(i<tks.size() && tks[i].c<end)
			{
				wi.push_back(tks[i]);
				i++;
			}
			if(!wi.empty())
				rate.push_back(wi.size()*3600.0/winsize);
			cur=end;
		}
	}
	sort(rate.begin(),rate.end());
	
	cout<<"请输入阈值百分数(例 0.5 0.9) ：";
	double low,high,u1,u2;
	cin>>u1>>u2;
	cout<<endl;
	low=per(rate,u1);
	high=per(rate,u2);
	
	ans rrans=rr(tks,svs);
	ans sa=run(tks,svs,winsize,high,low,'A');
	ans sb=run(tks,svs,winsize,high,low,'B');
	ans sc=run(tks,svs,winsize,high,low,'C');
	ans dsa=run(tks,svs,winsize,high,low,'D');
	
	cout<<fixed<<setprecision(3);
	cout<<"\n结果如下：\n\n";
	cout<<"算法\t\t总时间T(s)\t\t能耗(kJ)\t\t平均排队时长(s)\n";
	cout<<"轮询法\t\t"<<rrans.t<<"\t\t"<<rrans.e/1000<<"\t"<<rrans.s<<"\n";
	cout<<"A(节能)\t\t"<<sa.t<<"\t\t"<<sa.e/1000<<"\t\t"<<sa.s<<"\n";
	cout<<"B(效率)\t\t"<<sb.t<<"\t\t"<<sb.e/1000<<"\t\t"<<sb.s<<"\n";
	cout<<"DSA\t\t"<<dsa.t<<"\t\t"<<dsa.e/1000<<"\t\t"<<dsa.s<<"\n";
	
	cout<<"\n性能提升对比：\n";
	cout<<"DSA算法相比静态A（节能）策略平均排队时间降低 "<<(sa.s-dsa.s)/sa.s*100<<"%，";
	cout<<"相比静态B（效率）策略能耗降低 "<<(sb.e-dsa.e)/sb.e*100<<"%。\n";
	cout<<"相比于轮询法，DSA算法总时间降低 "<<(rrans.t-dsa.t)/rrans.t*100<<"%，";
    cout<<"总能耗降低"<<(rrans.e-dsa.e)/rrans.e*100<<"%，";
    cout<<"平均排队时间降低"<<(rrans.s-dsa.s)/rrans.s*100<<"%。\n";
	
	return 0;
}
