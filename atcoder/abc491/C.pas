program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections;
var
	n, b, i: int8;
	x, y: int32;
	ch: char;
	ans: boolean;
	s: string;
	a: TList<int32>;
	c0, c: array [0 .. 9] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure dfs(x: int32; j: int8);
var
	i: int8;
begin
	if j = 0 then
		a.Add(x)
	else
		for i := 0 to b-1 do
			if c0[i] > 0 then begin
				dec(c0[i]);
				dfs(x * b + i, j-1);
				inc(c0[i]);
			end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	readln(b);
	n := length(s);

	for i := 0 to 9 do c0[i] := 0;

	for ch in s do begin
		i := ord(ch) - ord('0');
		inc(c0[i]);
	end;

	a := TList<int32>.Create;
	for i := 1 to b-1 do
		if c0[i] > 0 then begin
			dec(c0[i]);
			dfs(i, n-1);
			inc(c0[i]);
		end;

	for x in a do begin
		y := x;
		ans := true;
		for i := 0 to b-1 do c[i] := 0;

		while (y > 0) and ans do begin
			i := y mod 10;
			if c[i] = c0[i] then
				ans := false
			else begin
				inc(c[i]);
				y := y div 10;
			end;
		end;

		if ans then begin
			i := 0;
			while (i < b) and (c[i] = c0[i]) do inc(i);
			if i = b then writeln(x);
		end;
	end;

	a.Free;
end.
