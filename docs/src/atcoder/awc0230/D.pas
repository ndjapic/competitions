program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #TLE
uses
	math;
const
	NN = 3000;
var
	n, i, l, r, ans: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure dfs(x, y, a0, sw: int32; d: char);
begin
	if x > y then
		ans := min(ans, sw)
	else if sw <= ans then begin
		if (d = 'L') and (l <= abs(a[x] - a0)) and (abs(a[x] - a0) <= r) then
			dfs(x+1, y, a[x], sw, d);
		if (d = 'R') and (l <= abs(a[y] - a0)) and (abs(a[y] - a0) <= r) then
			dfs(x, y-1, a[y], sw, d);
		if (d = 'R') and (l <= abs(a[x] - a0)) and (abs(a[x] - a0) <= r) then
			dfs(x+1, y, a[x], sw+1, 'L');
		if (d = 'L') and (l <= abs(a[y] - a0)) and (abs(a[y] - a0) <= r) then
			dfs(x, y-1, a[y], sw+1, 'R');
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, l, r);

	for i := 1 to n do read(a[i]);
	readln;

	ans := 1 shl 30;
	dfs(2, n, a[1], 0, 'L');
	dfs(1, n-1, a[n], 0, 'R');
	if ans = 1 shl 30 then ans := -1;
	writeln(ans);
end.
