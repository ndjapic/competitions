program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	generics.collections, generics.defaults, math;
var
	n, m, i, x, ans1, ans2: int32;
	s, d: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, m);

	s := tlist<int32>.create;
	d := tlist<int32>.create;

	for i := 0 to m-1 do begin
		read(x);
		s.add(x);
		s.exchange(i, random(i+1));
	end;
	readln;
	s.sort;

	d.clear;
	d.add(0);
	d.add(0);
	for i := 2 to m-1 do begin
		d.add(s[i] - s[i-1]);
		d.exchange(i-1, random(i));
	end;
	d.sort;
	ans1 := max(d[m-2], (d[m-1] + 1) div 2);

	d.clear;
	d.add(0);
	d.add(0);
	for i := 1 to m-2 do begin
		d.add(s[i] - s[i-1]);
		d.exchange(i-1, random(i));
	end;
	d.sort;
	ans2 := max(d[m-2], (d[m-1] + 1) div 2);

	if m > 2 then
		writeln(min(ans1, ans2))
	else
		writeln(1);

	s.free;
	d.free;
end.
