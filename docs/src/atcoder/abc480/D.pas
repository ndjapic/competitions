program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, q, i, j: int32;
	l, r: int64;
	a: array [1 .. NN] of int32;
	s, s2: array [0 .. NN] of int64;
	nc2: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function bisect(x: int64): int32;
var
	l, r, m: int32;
begin
	l := 0;
	r := n;
	while r - l > 1 do begin
		m := (r + l) div 2;
		if x <= nc2[m] then
			r := m
		else
			l := m;
	end;
	result := r;
end;

function pre(x: int64): int64;
var
	i: int32;
begin
	i := bisect(x);
	result := s2[i-1] + s[x - nc2[i-1]];
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	s[0] := 0;
	s2[0] := 0;
	nc2[0] := 0;
	for i := 1 to n do begin
		read(a[i]);
		s[i] := s[i-1] + a[i];
		s2[i] := s2[i-1] + s[i];
		nc2[i] := nc2[i-1] + i;
	end;

	for j := 1 to q do begin
		readln(l, r);
		writeln(pre(r) - pre(l-1));
	end;
end.
