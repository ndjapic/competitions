program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 200 * 1000;
	TT = 512 * 1024;
	{INF = (1 shl 20) - 1;}
	INF = 1 shl 20;
var
	notc, tci, n, i, k, x, v, ans: int32;
	{a: tlist<int32>;
	st, qt: array [1 .. TT] of record
		a, o: int32;
	end;}
	a: array [1 .. NN] of int32;
	c: array [1 .. 2*INF] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure build(v, l, r: int32);
var
	m: int32;
begin
	if l < r then begin
		m := (l+r) div 2;
		build(2*v, l, m);
		build(2*v+1, m+1, r);
		st[v].a := st[2*v].a and st[2*v+1].a;
		st[v].o := st[2*v].o or st[2*v+1].o;
	end else begin
		st[v].a := a[l];
		st[v].o := a[l];
	end;
end;

procedure query(v, vl, vr, l, r: int32);
var
	m: int32;
begin
	if (r < vl) or (vr < l) then begin
		qt[v].a := INF;
		qt[v].o := 0;
	end else if (l <= vl) and (vr <= r) then
		qt[v] := st[v]
	else begin
		m := (vl+vr) div 2;
		query(2*v, vl, m, l, r);
		query(2*v+1, m+1, vr, l, r);
		qt[v].a := qt[2*v].a and qt[2*v+1].a;
		qt[v].o := qt[2*v].o or qt[2*v+1].o;
	end;
end;

procedure dfs(v, k: int32);
var
	j: int32;
begin
	if v >= INF then
	else begin
		if c[2*v] >= k then
			dfs(2*v, k)
		else if c[2*v+1] >= k then
			dfs(2*v+1, k)
		else begin
			for j := 0 to k do begin
				dfs(2*v, j);
				dfs(2*v+1, k-j);
			end;
		end;
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	{a := tlist<int32>.Create;}

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);

		{a.Clear;
		for i := 1 to n do begin
			read(x);
			a.add(x);
			a.exchange(i-1, random(i));
		end;
		readln;
		a.Sort;
		build(1, 0, n-1);

		ans := INF;
		for i := k to n do begin
			query(1, 0, n-1, i-k, i-1);
			ans := min(ans, qt[1].o - qt[1].a);
		end;}


		for i := 1 to n do begin
			read(a[i]);
			v := INF + a[i];
			while v > 0 do begin
				inc(c[v]);
				v := v div 2;
			end;
		end;
		readln;

		v := 1;
		for e := 19 downto 0 do begin
			if c[2*v] >= k then
				v 
		end;

		writeln(ans);

		for i := 1 to n do begin
			v := INF + a[i];
			while v > 0 do begin
				dec(c[v]);
				v := v div 2;
			end;
		end;

	end;
	{a.Free;}
end.
