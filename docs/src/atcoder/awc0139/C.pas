program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, m, i, j, l, r, s: int32;
	o: int8;
	k: int64;
	ch: char;
	w: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure encrypt(var s: int32; d: int32);
var
	j, o: int32;
	ch: char;
begin
	if odd(s) then begin

		if odd(d) then
			for j := 1 to m div 2 do begin
				ch := w[j];
				w[j] := w[m-j+1];
				w[m-j+1] := ch;
			end;

	end else begin

		inc(s, m * d);
		for j := 1 to m do begin
			o := ord(w[j]) + d;

			if o > ord('z') then begin
				dec(o, 26);
				dec(s, 26);
			end;

			w[j] := chr(o);
		end;

	end;
	dec(k, d);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for i := 1 to n do begin
		readln(w);
		m := length(w);

		s := -96 * m;
		for ch in w do inc(s, ord(ch));

		encrypt(s, 1);

		if odd(s) then begin
			k := k mod 2;
			encrypt(s, k mod 2)
		end else begin

		end;

		writeln(w);
	end;
end.
